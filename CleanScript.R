library(tidyverse)
library(janitor)
library(readr)
library(skimr)

dep  <- read_csv("student_depression_dataset.csv") %>% clean_names()
cop  <- read_csv("Student_Mental_Stress_and_Coping_Mechanisms.csv") %>% clean_names()
life <- read_csv("Mental_Health_Lifestyle_Dataset.csv") %>% clean_names()


# Look at the column names
names(dep)
names(cop)
names(life)

glimpse(dep)
glimpse(cop)
glimpse(life)

# selecy only useful column and basic check
dep_sel <- dep %>%
  select(age, gender, city, sleep_duration,
         academic_pressure, work_pressure, financial_stress,
         depression)

skim(dep_sel)


cop_sel <- cop %>%
  select(age, gender, mental_stress_level,
         stress_coping_mechanisms, sleep_duration_hours_per_night)

skim(cop_sel)


cop_sel %>%
  count(stress_coping_mechanisms, sort = TRUE) %>%
  mutate(rank = row_number())

life_sel <- life %>%
  select(country, age, gender, sleep_hours, stress_level)

skim(life_sel)


# Standardize Gender

# ---- DEPRESSION ----
g <- tolower(trimws(dep_sel$gender))
g[g %in% c("m","male")] <- "Male"
g[g %in% c("f","female")] <- "Female"
g[g %in% c("other","nonbinary","non-binary","nb")] <- "Other"
g[g %in% c("prefer not to say","rather not say","decline")] <- "Prefer not to say"
g[g == "" | is.na(g)] <- NA
# any remaining non-empty text -> Other
g[!is.na(g) & g != "" & !(g %in% c("Male","Female","Other","Prefer not to say"))] <- "Other"
dep_sel$gender <- factor(g, levels = c("Male","Female","Other","Prefer not to say"))
table(dep_sel$gender, useNA = "ifany")

# ---- STRESS & COPING ----
g <- tolower(trimws(cop_sel$gender))
g[g %in% c("m","male")] <- "Male"
g[g %in% c("f","female")] <- "Female"
g[g %in% c("other","nonbinary","non-binary","nb")] <- "Other"
g[g %in% c("prefer not to say","rather not say","decline")] <- "Prefer not to say"
g[g == "" | is.na(g)] <- NA
g[!is.na(g) & g != "" & !(g %in% c("Male","Female","Other","Prefer not to say"))] <- "Other"
cop_sel$gender <- factor(g, levels = c("Male","Female","Other","Prefer not to say"))
table(cop_sel$gender, useNA = "ifany")


# ---- STRESS & COPING ----
g <- tolower(trimws(cop_sel$gender))
g[g %in% c("m","male")] <- "Male"
g[g %in% c("f","female")] <- "Female"
g[g %in% c("other","nonbinary","non-binary","nb")] <- "Other"
g[g %in% c("prefer not to say","rather not say","decline")] <- "Prefer not to say"
g[g == "" | is.na(g)] <- NA
g[!is.na(g) & g != "" & !(g %in% c("Male","Female","Other","Prefer not to say"))] <- "Other"
cop_sel$gender <- factor(g, levels = c("Male","Female","Other","Prefer not to say"))
table(cop_sel$gender, useNA = "ifany")



# DEPRESSION: sleep_duration text -> numeric midpoint
s <- tolower(trimws(dep_sel$sleep_duration))
x <- rep(NA_real_, length(s))
x[grepl("less", s)] <- 4.5
x[grepl("5-6", s)] <- 5.5
x[grepl("6-7", s)] <- 6.5
x[grepl("7-8", s)] <- 7.5
x[grepl("more", s)] <- 9.0
dep_sel$sleep_hours <- pmin(pmax(x, 0), 16)
table(dep_sel$sleep_duration, useNA="ifany"); summary(dep_sel$sleep_hours)

# COPING: numeric already → coerce + clip
cop_sel$sleep_hours <- pmin(pmax(as.numeric(cop_sel$sleep_duration_hours_per_night), 0), 16)
summary(cop_sel$sleep_hours)
# LIFESTYLE: numeric already → coerce + clip
life_sel$sleep_hours <- pmin(pmax(as.numeric(life_sel$sleep_hours), 0), 16)
summary(life_sel$sleep_hours)



# start from your existing cop_sel
cs <- tolower(trimws(cop_sel$stress_coping_mechanisms))

# very simple buckets (leave others as-is)
cs_simple <- ifelse(grepl("walk|hike|nature", cs), "walking",
                    ifelse(grepl("exercise|gym|workout|run|sport", cs), "exercise",
                           ifelse(grepl("meditat|mindful|yoga|breath", cs), "meditation_yoga",
                                  ifelse(grepl("music|song|listen", cs), "music",
                                         ifelse(grepl("read|book", cs), "reading",
                                                ifelse(grepl("talk|friend|family|chat", cs), "talking",
                                                       ifelse(grepl("social", cs), "social_media",
                                                              ifelse(grepl("game", cs), "gaming", "other"))))))))

cop_sel$coping_strategy_simple <- cs_simple

# quick check
table(cop_sel$coping_strategy_simple, useNA = "ifany")

summary(dep_sel$age)
summary(cop_sel$age)
summary(life_sel$age)

# ---- DEPRESSION ----
a <- suppressWarnings(as.numeric(dep_sel$age))
a[ a < 12 | a > 80 ] <- NA
dep_sel$age <- a
summary(dep_sel$age)
# ---- STRESS & COPING ----
a <- suppressWarnings(as.numeric(cop_sel$age))
a[ a < 12 | a > 80 ] <- NA
cop_sel$age <- a
summary(cop_sel$age)
# ---- LIFESTYLE ----
a <- suppressWarnings(as.numeric(life_sel$age))
a[ a < 12 | a > 80 ] <- NA
life_sel$age <- a
summary(life_sel$age)


glimpse(dep_sel)
glimpse(cop_sel)
glimpse(life_sel)

# Rank coping mechanisms by frequency
cop_sel %>%
  count(coping_strategy_simple, sort = TRUE) %>%
  mutate(rank = row_number())

# Save cleaned versions
write_csv(dep_sel,  "depression_clean.csv")
write_csv(cop_sel, "coping_clean.csv")
write_csv(life_sel, "lifestyle_clean.csv")

# Quick check: confirm files exist
list.files(pattern = "_clean.csv")

library(tidyverse)

# Load the cleaned coping data
cop_sel <- read_csv("coping_clean.csv")

# Rank coping mechanisms by frequency
cop_sel %>%
  count(coping_strategy_simple, sort = TRUE) %>%
  mutate(rank = row_number())


library(tidyverse)

# Load the cleaned coping data
cop_sel <- read_csv("coping_clean.csv")

# Create new coping strategy groups
cop_sel <- cop_sel %>%
  mutate(coping_strategy_group = case_when(
    stress_coping_mechanisms %in% c("Meditation", "Yoga") ~ "Mindful Relaxation",
    stress_coping_mechanisms %in% c("Talking to Friends", "Social Media Engagement") ~ "Social Connection",
    stress_coping_mechanisms %in% c("Reading", "Spending Time Alone") ~ "Self-Reflection",
    stress_coping_mechanisms == "Travelling" ~ "Recreation",
    stress_coping_mechanisms == "Exercise" ~ "Exercise",
    stress_coping_mechanisms == "Walking or Nature Walks" ~ "Nature Relaxation",
    stress_coping_mechanisms == "Watching Sports" ~ "Passive Leisure",
    TRUE ~ NA_character_  # or "Other" if you want to group leftovers
  ))

# Count each group and rank them
coping_group_summary <- cop_sel %>%
  count(coping_strategy_group, sort = TRUE) %>%
  mutate(rank = row_number())

# View summary in console
print(coping_group_summary)

# Save the summary to a CSV file
write_csv(coping_group_summary, "coping_group_summary.csv")

# Optional: quick check that file is saved
list.files(pattern = "coping_group_summary.csv")
