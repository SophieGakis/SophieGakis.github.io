data_clean
================
Kate Dunn
2026-12-02

### Data Import from NHANES - Data Sets and variables to pull

NHANES 2017-2018

Demographics: DEMO_J - variables RIAGENDR - Gender, RIDAGEYR - Age in
years at screening, RIDRETH1 - Race/Hispanic origin, RIDRETH3 -
Race/Hispanic origin w/ NH Asian, DMDEDUC2 - Education level - Adults
20+, DMDMARTL - Marital status, INDHHIN2 - Annual household income,
DMDHHSIZ - Total number of people in the Household, DMDCITZN -
Citizenship status, DMDHHSZA - \# of children 5 years or younger in HH,
DMDHHSZB - \# of children 6-17 years old in HH, DMDYRSUS - Length of
time in US. INDFMPIR - Ratio of family income to poverty

Home Characteristics: HOQ_J - variables HOD050 - Number of rooms in home
HOQ065 - Home owned, bought, rented, other

Income Char: INQ_J - variables IND235 - Monthly family income

Occupation: OCQ_J - variables: OCD150 - Type of work done last week
OCQ180 - Hours worked last week at all jobs OCQ210 - Usually work 35 or
more hours per week OCQ260 - Description of job/work situation OCD270 -
Number of months working in the main job OCQ670 - Overall work schedule
past 3 months OCQ380 - Main reason did not work last week OCD390G - Kind
of work you have done the longest OCD395 - Duration of longest job
(months)

Depression: DPQ_J - variables: DPQ010 - Have little interest in doing
things DPQ020 - Feeling down, depressed, or hopeless DPQ030 - Trouble
sleeping or sleeping too much DPQ040 - Feeling tired or having little
energy DPQ050 - Poor appetite or overeating DPQ060 - Feeling bad about
yourself DPQ070 - Trouble concentrating on things DPQ080 - Moving or
speaking slowly or too fast DPQ090 - Thought you would be better off
dead DPQ100 - Difficulty these problems have caused

# Importing the NHANES data sets

``` r
library(nhanesA)
library(tidyverse)

demographics = nhanes("DEMO_J", translated = FALSE)  
house_char = nhanes("HOQ_J", translated = FALSE)   
income_char = nhanes("INQ_J", translated = FALSE)    
occupation = nhanes("OCQ_J", translated = FALSE)
depression = nhanes("DPQ_J")
na_codes = function(x, codes) replace(x, x %in% codes, NA)

nhanes_df =
  demographics |>
    left_join(house_char, by = "SEQN") |>
    left_join(income_char, by = "SEQN") |>
    left_join(occupation, by = "SEQN") |>
    left_join(depression, by = "SEQN") |>
    select(SEQN,
           RIAGENDR, 
           RIDAGEYR,
           RIDRETH1, 
           RIDRETH3,
           DMDEDUC2, 
           DMDMARTL,
           INDHHIN2,
           DMDHHSIZ,
           DMDCITZN,
           DMDHHSZA,
           DMDHHSZB,
           DMDYRSUS, 
           INDFMPIR, 
           HOD050, 
           HOQ065,  
           IND235, 
           OCD150, 
           OCQ180, 
           OCQ210, 
           OCQ260, 
           OCD270, 
           OCQ670, 
           OCQ380, 
           OCD390G, 
           OCD395, 
           DPQ010, 
           DPQ020, 
           DPQ030, 
           DPQ040, 
           DPQ050, 
           DPQ060, 
           DPQ070, 
           DPQ080, 
           DPQ090, 
           DPQ100, 
           SDMVPSU, 
           SDMVSTRA, 
           WTMEC2YR)

nhanes_df_cleaned = 
  nhanes_df |>
    rename(
      id = SEQN,
      gender = RIAGENDR,
      age = RIDAGEYR,
      race_eth = RIDRETH1,
      race_eth_asian = RIDRETH3,
      education = DMDEDUC2,
      marital_status = DMDMARTL,
      household_income = INDHHIN2,
      household_size = DMDHHSIZ,
      citizenship = DMDCITZN,
      children_0_5 = DMDHHSZA,
      children_6_17 = DMDHHSZB,
      years_in_us = DMDYRSUS,
      poverty_ratio = INDFMPIR,
      num_rooms = HOD050,
      home_ownership = HOQ065,
      monthly_family_income = IND235,
      work_last_week = OCD150,
      hours_worked = OCQ180,
      usually_full_time = OCQ210,
      job_type = OCQ260,
      months_main_job = OCD270,
      work_schedule = OCQ670,
      reason_not_working = OCQ380,
      longest_job_type = OCD390G,
      longest_job_months = OCD395,
      little_interest = DPQ010,
      feeling_depressed = DPQ020,
      sleep_trouble = DPQ030,
      fatigue = DPQ040,
      appetite_problems = DPQ050,
      feeling_bad_self = DPQ060,
      trouble_concentrating = DPQ070,
      psychomotor_change = DPQ080,
      death_thoughts = DPQ090,
      depression_difficulty = DPQ100, 
      psu = SDMVPSU, 
      strata = SDMVSTRA, 
      mec_weight = WTMEC2YR) |> 
    mutate(
    across(where(is.numeric) & !c(mec_weight, poverty_ratio), round),
    across(c(education, citizenship, home_ownership, work_last_week,
             usually_full_time, little_interest:depression_difficulty),
           \(x) na_codes(x, c(7, 9))),
    across(c(marital_status, household_income, monthly_family_income,
             years_in_us, job_type, work_schedule, reason_not_working),
           \(x) na_codes(x, c(77, 99))),
    num_rooms = na_codes(num_rooms, c(777, 999)),
    across(c(hours_worked, months_main_job, longest_job_months),
           \(x) na_codes(x, c(77777, 99999)))
    ) |>
  mutate(
    across(c(age, household_size, children_0_5, children_6_17, poverty_ratio,
             num_rooms, hours_worked, months_main_job, longest_job_months),
           as.numeric),
    gender = factor(
      gender, 
      levels = 1:2, 
      labels = c("Male", "Female")),
    race_eth = factor(
      race_eth, 
      levels = 1:5,
      labels = c("Mexican American", "Other Hispanic", "NH White",
                 "NH Black", "Other/Multiracial")),
    race_eth_asian = factor(
      race_eth_asian, 
      levels = c(1:4, 6, 7),
      labels = c("Mexican American", "Other Hispanic", "NH White",
                 "NH Black", "NH Asian", "Other/Multiracial")),
    education = factor(
      education, 
      levels = 1:5,
      labels = c("<9th grade", "9-11th grade", "HS/GED",
                 "Some college/AA", "College grad+")),
    marital_status = factor(
      marital_status, 
      levels = 1:6,
      labels = c("Married", "Widowed", "Divorced", "Separated",
                 "Never married", "Living with partner")),
    household_income = factor(
      household_income,
      levels = c(1:10, 14, 15, 13, 12),
      labels = c("0-4,999", "5,000-9,999", "10,000-14,999", "15,000-19,999",
                 "20,000-24,999", "25,000-34,999", "35,000-44,999",
                 "45,000-54,999", "55,000-64,999", "65,000-74,999",
                 "75,000-99,999", "100,000+", "Under 20,000", "20,000+")),
    citizenship = factor(
      citizenship, 
      levels = 1:2,
      labels = c("Citizen", "Not a citizen")),
    years_in_us = factor(
      years_in_us, 
      levels = 1:9,
      labels = c("<1", "1-<5", "5-<10", "10-<15", "15-<20",
                 "20-<30", "30-<40", "40-<50", "50+"),
      ordered = TRUE),
    home_ownership = factor(
      home_ownership, 
      levels = 1:3,
      labels = c("Owned/being bought", "Rented", "Other")),
    monthly_family_income = factor(
      monthly_family_income, 
      levels = 1:12,
      ordered = TRUE),
    work_last_week = factor
    (work_last_week, 
      levels = 1:4,
      labels = c("Working", "Has job, not at work",
                 "Looking for work", "Not working")),
    usually_full_time = factor(
      usually_full_time, 
      levels = 1:2,
      labels = c("Yes", "No")),
    job_type = factor(
      job_type, 
      levels = 1:6,
      labels = c("Private", "Federal gov", "State gov", "Local gov",
                 "Self-employed", "Unpaid family work")),
    work_schedule = factor(
      work_schedule, 
      levels = c(1, 2, 3, 5),
      labels = c("Daytime 9-5", "Evenings/nights",
                 "Early mornings", "Variable")),
    reason_not_working = factor(
      reason_not_working, 
      levels = 1:7,
      labels = c("House/family care", "School", "Retired", "Health reasons",
                 "Layoff", "Disabled", "Other")),
    longest_job_type = factor(
      longest_job_type, 
      levels = 1:4,
      labels = c("Other occupation", "Same as current",
                 "Armed forces", "Never worked"))
  )

view(nhanes_df_cleaned)

saveRDS(nhanes_df_cleaned, "nhanes_df_cleaned.rds")

#Creating composite PH9 depression scoring

#Object list of variables in phq survey
phq_vars <- c("little_interest", "feeling_depressed", 
              "sleep_trouble", "fatigue",
              "appetite_problems", "feeling_bad_self",
              "trouble_concentrating","psychomotor_change",
              "death_thoughts")

#Scoring key for maping
scoring <- c("Not at all" = 0,
             "Several days" = 1,
             "More than half the days" = 2,
             "Nearly every day" = 3)

#Creating new df with phq variables scores as temp numerics to compute a composite sum 
nhanes_df_phq9= nhanes_df_cleaned %>%
  mutate(
         .points = across(all_of(phq_vars), ~unname(scoring[as.character(.x)])),
         depression_score = if_else(complete.cases(.points), rowSums(.points), NA_real_),
         depression_cat = case_when(
           depression_score <= 4 ~"None/minimal",
           depression_score <= 9 ~ "Mild",
           depression_score <= 14 ~ "Moderate",
           depression_score <= 19 ~ "Moderatley severe",
           depression_score <= 27 ~ "Severe"
         ),
         depression_cat = factor(depression_cat,
                                 levels = c("None/minimal","Mild","Moderate", 
                                            "Moderatley severe","Severe"))
         )%>%
  select(-.points)

table(nhanes_df_phq9$depression_score)
```

    ## 
    ##    0    1    2    3    4    5    6    7    8    9   10   11   12   13   14   15 
    ## 1721  687  578  441  345  247  193  155  133  109   91   74   48   39   40   30 
    ##   16   17   18   19   20   21   22   23   24   25 
    ##   35   21   26   12   11   13   10    4    3    2

``` r
table(nhanes_df_phq9$depression_cat)
```

    ## 
    ##      None/minimal              Mild          Moderate Moderatley severe 
    ##              3772               837               292               124 
    ##            Severe 
    ##                43

``` r
saveRDS(nhanes_df_phq9, "nhanes_df_phq9.rds")

#Doing exploratory analysis of housing variables and depression

#Depression score plot = seriously right skewed consider transformation
nhanes_df_phq9 %>%
  ggplot(aes(x = depression_score))+
  geom_histogram()
```

    ## `stat_bin()` using `bins =
    ## 30`. Pick better value
    ## `binwidth`.

    ## Warning: Removed 4186 rows containing
    ## non-finite outside the scale
    ## range (`stat_bin()`).

![](data_clean_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

``` r
nhanes_df_phq9 %>%
  ggplot(aes(x = home_ownership, y = depression_score))+
  geom_boxplot()
```

    ## Warning: Removed 4186 rows containing
    ## non-finite outside the scale
    ## range (`stat_boxplot()`).

![](data_clean_files/figure-gfm/unnamed-chunk-1-2.png)<!-- -->
