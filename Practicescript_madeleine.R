library(readr)
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)

# -----------------------------------------------------------------------------
# 0. Download raw files to a temporary directory
# -----------------------------------------------------------------------------
tmp <- tempdir()

aioe_url <- "https://github.com/AIOE-Data/AIOE/raw/main/AIOE_DataAppendix.xlsx"
lm_url   <- "https://github.com/AIOE-Data/AIOE/raw/main/Language%20Modeling%20AIOE%20and%20AIIE.xlsx"
ig_url   <- "https://github.com/AIOE-Data/AIOE/raw/main/Image%20Generation%20AIOE%20and%20AIIE.xlsx"
xw_url   <- "https://nces.ed.gov/ipeds/cipcode/Files/CIP2020_SOC2018_Crosswalk.xlsx"
cip_url  <- "https://nces.ed.gov/ipeds/cipcode/Files/CIPCode2020.csv"
sc_url   <- paste0("https://ed-public-download.scorecard.network/downloads/",
                   "Most-Recent-Cohorts-Field-of-Study_06102026.zip")

aioe_file <- file.path(tmp, "AIOE_DataAppendix.xlsx")
lm_file   <- file.path(tmp, "LanguageModeling_AIOE.xlsx")
ig_file   <- file.path(tmp, "ImageGeneration_AIOE.xlsx")
xw_file   <- file.path(tmp, "CIP2020_SOC2018_Crosswalk.xlsx")
cip_file  <- file.path(tmp, "CIPCode2020.csv")
sc_zip    <- file.path(tmp, "fos.zip")

download.file(aioe_url, aioe_file, mode = "wb", quiet = TRUE)
download.file(lm_url,   lm_file,   mode = "wb", quiet = TRUE)
download.file(ig_url,   ig_file,   mode = "wb", quiet = TRUE)
download.file(xw_url,   xw_file,   mode = "wb", quiet = TRUE)
download.file(cip_url,  cip_file,  mode = "wb", quiet = TRUE)
download.file(sc_url,   sc_zip,    mode = "wb", quiet = TRUE)

sc_csv <- unzip(sc_zip, exdir = file.path(tmp, "fos"))
sc_csv <- sc_csv[grepl("Field-of-Study\\.csv$", sc_csv)][1]

# -----------------------------------------------------------------------------
# 1. AI exposure by occupation (SOC)
#    AIOE scores are standardized (mean 0, SD 1). Higher = more exposed to AI.
# -----------------------------------------------------------------------------
aioe <- read_excel(aioe_file, sheet = "Appendix A") |>
  rename(soc = `SOC Code`, occupation = `Occupation Title`, aioe = AIOE) |>
  select(soc, occupation, aioe)

lm <- read_excel(lm_file, sheet = "LM AIOE") |>
  rename(soc = `SOC Code`, aioe_language = `Language Modeling AIOE`) |>
  select(soc, aioe_language)

ig <- read_excel(ig_file, sheet = "IG AIOE") |>
  rename(soc = `SOC Code`, aioe_image = `Image Generation AIOE`) |>
  select(soc, aioe_image)

exposure <- aioe |>
  left_join(lm, by = "soc") |>
  left_join(ig, by = "soc")

# -----------------------------------------------------------------------------
# 2. CIP (2020) -> SOC (2018) crosswalk
#    A major maps to one or more occupations. Drop the "NO MATCH" sentinel.
#    Normalize the dotted 6-digit CIP (e.g. "11.0701") to the 4-digit key
#    ("1107") used by the College Scorecard field-of-study file.
# -----------------------------------------------------------------------------
crosswalk <- read_excel(xw_file, sheet = "CIP-SOC") |>
  rename(cip6 = CIP2020Code, cip_title = CIP2020Title,
         soc  = SOC2018Code, soc_title = SOC2018Title) |>
  filter(soc != "99-9999") |>
  mutate(cip4 = str_sub(str_remove(cip6, fixed(".")), 1, 4)) |>
  distinct(cip4, soc, .keep_all = TRUE)

# -----------------------------------------------------------------------------
# 2b. CIP family (2-digit) labels, from the official NCES CIP 2020 code file
#     The CSV wraps every value as an Excel text guard (e.g. ="01"), so strip
#     that first. The family-header row is the one whose CIPCode equals its
#     CIPFamily. broad_field is the official NCES title (title-cased, trailing
#     period removed). broad_field_short is a chart-friendly label I maintain by
#     hand, keyed to the family code; it is a convenience, not an NCES label.
# -----------------------------------------------------------------------------
unguard <- function(x) str_replace_all(x, '^="?|"$', "")

cip_families <- read_csv(cip_file, col_types = cols(.default = col_character())) |>
  transmute(fam = unguard(CIPFamily), code = unguard(CIPCode), title = CIPTitle) |>
  filter(code == fam) |>
  distinct(fam, title) |>
  mutate(broad_field = title |>
           str_remove("\\.$") |>
           str_to_title() |>
           str_replace_all("\\bAnd\\b", "and") |>
           str_replace_all("\\bOf\\b", "of")) |>
  select(fam, broad_field)

broad_field_short <- tribble(
  ~fam, ~broad_field_short,
  "01", "Agriculture",              "03", "Natural Resources",
  "04", "Architecture",             "05", "Area & Ethnic Studies",
  "09", "Communication",            "10", "Communications Tech",
  "11", "Computer Science",         "12", "Culinary & Personal Svc",
  "13", "Education",                "14", "Engineering",
  "15", "Engineering Tech",         "16", "Foreign Languages",
  "19", "Family & Consumer Sci",    "22", "Legal",
  "23", "English",                  "24", "Liberal Arts",
  "25", "Library Science",          "26", "Biological Sciences",
  "27", "Mathematics & Statistics", "28", "Military Science",
  "29", "Military Tech",            "30", "Interdisciplinary",
  "31", "Parks & Recreation",       "38", "Philosophy & Religion",
  "39", "Theology & Religion",      "40", "Physical Sciences",
  "41", "Science Tech",             "42", "Psychology",
  "43", "Homeland Security",        "44", "Public Administration",
  "45", "Social Sciences",          "46", "Construction Trades",
  "47", "Mechanic & Repair Tech",   "48", "Precision Production",
  "49", "Transportation",           "50", "Visual & Performing Arts",
  "51", "Health Professions",       "52", "Business",
  "54", "History"
)

cip_families <- cip_families |> left_join(broad_field_short, by = "fam")

# -----------------------------------------------------------------------------
# 3. Starting salary by major (College Scorecard, bachelor's degrees)
#    CREDLEV == 3 is Bachelor's Degree. EARN_MDN_1YR is median earnings one year
#    after completion. Aggregate institution-level values to a national median
#    per 4-digit CIP. "PrivacySuppressed" cells are treated as missing.
# -----------------------------------------------------------------------------
scorecard <- read_csv(
  sc_csv,
  col_types = cols(.default = col_character()),
  na = c("", "NA", "NULL", "PrivacySuppressed")
) |>
  filter(CREDLEV == "3") |>
  transmute(
    cip4        = str_pad(CIPCODE, 4, "left", "0"),
    cip_desc    = str_squish(str_remove(CIPDESC, "\\.$")),
    earn_1yr    = suppressWarnings(as.numeric(EARN_MDN_1YR)),
    earn_4yr    = suppressWarnings(as.numeric(EARN_MDN_4YR)),
    grad_count  = suppressWarnings(as.numeric(EARN_COUNT_WNE_1YR))
  )

salary <- scorecard |>
  filter(!is.na(earn_1yr)) |>
  group_by(cip4) |>
  summarise(
    field_of_study         = first(cip_desc),
    median_starting_salary = round(median(earn_1yr, na.rm = TRUE)),
    median_salary_4yr      = round(median(earn_4yr, na.rm = TRUE)),
    n_institutions         = n(),
    n_graduates            = sum(grad_count, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 4. Major-level AI exposure
#    Average the occupation-level AIOE scores across every occupation a major
#    maps to. Attach the standardized scores to the salary table.
# -----------------------------------------------------------------------------
major_exposure <- crosswalk |>
  inner_join(exposure, by = "soc") |>
  group_by(cip4) |>
  summarise(
    n_occupations    = n_distinct(soc),
    ai_exposure       = mean(aioe, na.rm = TRUE),
    ai_exposure_language = mean(aioe_language, na.rm = TRUE),
    ai_exposure_image    = mean(aioe_image, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 5. Final major-level dataset
#    Keep majors that have BOTH a starting salary and an AI-exposure score.
#    Add a 0-100 percentile rank for AI exposure so a non-specialist can read
#    "how exposed is this major relative to all others" without needing to know
#    that the raw score is a z-score.
# -----------------------------------------------------------------------------
ai_salary_majors <- salary |>
  inner_join(major_exposure, by = "cip4") |>
  mutate(fam = str_sub(cip4, 1, 2)) |>
  left_join(cip_families, by = "fam") |>
  mutate(
    ai_exposure_percentile = round(100 * (rank(ai_exposure) - 1) / (n() - 1), 1)
  ) |>
  select(
    cip4, field_of_study, broad_field, broad_field_short,
    median_starting_salary, median_salary_4yr,
    ai_exposure, ai_exposure_percentile,
    ai_exposure_language, ai_exposure_image,
    n_occupations, n_institutions, n_graduates
  ) |>
  arrange(ai_exposure)

# Fail loudly if any major did not match an NCES CIP family label, rather than
# silently emitting NA or an "Other" bucket. This guards future data refreshes.
if (anyNA(ai_salary_majors$broad_field) ||
    anyNA(ai_salary_majors$broad_field_short)) {
  missing <- ai_salary_majors |>
    filter(is.na(broad_field) | is.na(broad_field_short)) |>
    distinct(fam = str_sub(cip4, 1, 2))
  stop("Unmapped CIP family codes (add them to the lookups): ",
       paste(missing$fam, collapse = ", "))
}

# -----------------------------------------------------------------------------
# 6. Supporting dataset: which occupations drive each major's exposure
# -----------------------------------------------------------------------------
major_occupations <- crosswalk |>
  inner_join(exposure, by = "soc") |>
  semi_join(ai_salary_majors, by = "cip4") |>
  transmute(
    cip4,
    field_of_study      = str_squish(str_remove(cip_title, "\\.$")),
    soc,
    occupation,
    ai_exposure          = round(aioe, 3),
    ai_exposure_language = round(aioe_language, 3),
    ai_exposure_image    = round(aioe_image, 3)
  ) |>
  arrange(cip4, desc(ai_exposure))

# round the standardized scores in the main table for readability
ai_salary_majors <- ai_salary_majors |>
  mutate(across(c(ai_exposure, ai_exposure_language, ai_exposure_image),
                \(x) round(x, 3))) 


# easy figure comparisons --------------------------------------
library(ggplot2)
library(ggthemes)
install.packages(pkg = "ggrepel")
library(ggrepel)
ggplot(ai_salary_majors, aes(x = median_starting_salary, y = ai_exposure))+
  geom_point(aes(color = broad_field_short),alpha = 0.6, size = 2)+
  geom_smooth(method = "lm", color = "black", se = TRUE, linewidth = 0.8)+
  geom_text_repel(data = slice_max(ai_salary_majors, ai_exposure, n= 5) %>%
                    bind_rows(slice_min(ai_salary_majors, ai_exposure, n = 5)),
                  aes(label = field_of_study), size = 2.5, max.overlaps = 10
  ) +
  scale_x_continuous(labels = scales::dollar) +
  labs(x = "Median Starting Salary", y = "AI Exposure (standardized)",
       color = NULL) +
  theme_bw()
  
# looks a mess, try larger category bins?----------------------------
# I also don't like all the labels, too busy 

# START HERE TO USE THESE ----------------------------------------------
ai_salary_majors_clean <- ai_salary_majors %>%
  mutate(broad_major_category = case_when(broad_field_short %in% 
                                            c("Computer Science", "Engineering", "Engineering Tech", "Mathematics & Statistics", "Physical Sciences", "Science Tech", "Architecture") ~ "STEM",
                                          broad_field_short %in% c("Transportation","Construction Trades", "Mechanic & Repair Tech", "Precision Production")~ "Trades",
                                          broad_field_short %in% c("Biological Sciences", "Health Professions", "Family & Consumer Sci", "Psychology", "Social Sciences") ~ "Health and Life Sciences",
                                          broad_field_short %in% c("Business", "Communication", "Communications Tech", "Public Administration") ~ "Business and Policy",
                                          broad_field_short %in% c("Natural Resources", "Parks & Recreation", "Natural Resources", "Agriculture") ~ "Nature",
                                          broad_field_short %in% c("English", "Theology & Religion", "Area & Ethnic Studies", "Philosophy & Religion", "Education", "Visual & Performing Arts", "History", "Culinary & Personal Svc", "Library Science") ~ "Arts and Humanities",
                                          broad_field_short %in% c("Interdisciplinary") ~ "Interdisciplinary",
                                          broad_field_short %in% c("Homeland Security", "Foreign Languages", "Military Tech", "Legal") ~"Government and Legal")) 

# Cleaner graph -------------------------------------------
install.packages(pkg = "RColorBrewer")
library(RColorBrewer)
ggplot(ai_salary_majors_clean, aes(x = median_starting_salary, y = ai_exposure))+
  geom_point(aes(color = broad_major_category), alpha = 0.6, size = 2)+
  geom_smooth(method = "lm", color = "black", se = TRUE, linewidth = 0.8)+
  scale_x_continuous(labels = scales::dollar)+
  ggtitle("AI exposure felt by major categories versus starting salary")+
  labs(x = "Median Starting Salary", y = "AI exposure (standardized)", color = "Major Category")+
  scale_color_brewer(palette = "Dark2")+
  theme_bw()

# this plot is a broad overview, and shows that salary does not predict ai exposure 
# to break it down further, it may be interesting to look at each category ai exposure without salary

ggplot(ai_salary_majors_clean, aes(x = reorder(broad_major_category, ai_exposure, median), 
                                   y = ai_exposure, fill = broad_major_category))+
  geom_boxplot(alpha = 0.7, show.legend = FALSE)+
  coord_flip()+
  scale_fill_brewer(palette = "Dark2")+
  labs(x = NULL, y = "AI Exposure (standardized)")+
  ggtitle("Which Majors experience the most AI exposure?")+
  theme_bw()
# this plot shows which categories have the most ai exposure 

#ai exposure and salary: facet wrap of each category (internal distribution)
# reorder by something meaningful 
# interactice component here? 
# size of people in each each major? 
ggplot(ai_salary_majors_clean, aes(median_starting_salary, ai_exposure)) +
  geom_point(aes(color = broad_major_category),alpha = 0.6) +
  geom_smooth(method = "lm", se = TRUE, color = "black") +
  facet_wrap(~ broad_major_category, nrow = 2, 
             labeller =label_wrap_gen(width = 15)) +
  scale_x_continuous(labels = scales::label_dollar(scale = 1e-3, suffix = "K"), 
                     breaks = c(30000, 60000, 90000)) +
  scale_y_continuous(breaks = c(-1, 0,1))+
  labs(x = "Median Starting Salary", y = "AI exposure (standardized)", color = "Major Category")+
  theme_bw()+
  theme(legend.position = "none", panel.spacing = unit(1, "lines"))+
  ggtitle("Distribution of AI exposure versus salary within major groups")
