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
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.4     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
demographics = nhanes("DEMO_J")  
house_char = nhanes("HOQ_J")   
income_char = nhanes("INQ_J")    
occupation = nhanes("OCQ_J")
depression = nhanes("DPQ_J")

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
           DPQ100)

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
      depression_difficulty = DPQ100)

view(nhanes_df_cleaned)
```
