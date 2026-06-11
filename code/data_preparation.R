library(haven)
library(readr)
library(dplyr)
library(stringr)
library(ggplot2)
library(tidyr)

data <- read_sav("HBSC2022_SchoolStart.sav")
data_csv <- read_csv("hbsc_merged.csv")

data <- data %>% inner_join(data_csv %>% select(id4, inhabitants_km2), by = "id4")


DAG_data <- data %>%
  select(schoolstarttijd, vlslqua1, vlslqua2, vlslqua3,
         vlslqua4, vlslqua5,
         vlsleep2, vlsleep3, wakesch, vlsleep6, vlsleep7,
         wakewkend, OKI, OWN, inhabitants_km2, vleduc,
         Age, edumo, edufa, id2, id3, vlsbirth,
         employmo, employfa, fasfamcar, fasbedroom,
         fascomputers, fasbathroom, fasdishwash, fasholidays) %>%
  drop_na(schoolstarttijd,
          vlsleep2, vlsleep3, wakesch, vlsleep6, vlsleep7,
          wakewkend, OKI, OWN, inhabitants_km2, vleduc,
          Age, edumo, edufa, id2, id3, vlsbirth,
          employmo, employfa, fasfamcar, fasbedroom,
          fascomputers, fasbathroom, fasdishwash, fasholidays) %>%
  filter(rowSums(!is.na(select(., vlslqua1:vlslqua5))) %in% 3:5)


##### CLASS ID #####


DAG_data <- DAG_data %>% filter(id3 != 9999)


##### SCHOOL START TIMES #####


wissel_count <- sum(DAG_data$schoolstarttijd == "Wissel", na.rm = TRUE)
print(paste("Number of 'Wissel' values:", wissel_count))

DAG_data <- DAG_data %>%
  filter(schoolstarttijd != "Wissel") %>%
  mutate(
    hours   = as.numeric(str_extract(schoolstarttijd, "\\d+(?=u)")),
    minutes = as.numeric(str_extract(schoolstarttijd, "(?<=u)\\d+(?=min)")),
    total_minutes = hours * 60 + minutes
  )

DAG_data <- DAG_data %>% mutate(schoolstart_minutes_past_8 = total_minutes - 480)


##### PARENTAL EDUCATION #####


DAG_data <- DAG_data %>%
  mutate(
    edumo_num = as.numeric(edumo),
    edufa_num = as.numeric(edufa),
    edumo_num = ifelse(edumo_num %in% c(5, 6), 0, edumo_num),
    edufa_num = ifelse(edufa_num %in% c(5, 6), 0, edufa_num)
  )

DAG_data <- DAG_data %>%
  mutate(
    edupa_num = pmax(edumo_num, edufa_num, na.rm = TRUE)
  )

education_labels <- c(
  "0" = "I don't know / Don’t see / Don’t have a father/mother",
  "1" = "Never studied",
  "2" = "Basic/primary studies",
  "3" = "Secondary studies",
  "4" = "(Applied) university studies or higher"
)

DAG_data <- DAG_data %>%
  mutate(
    parental_education_level = factor(edupa_num,
                                      levels = 0:4,
                                      labels = education_labels)
  )


##### PARENTAL EMPLOYMENT #####


DAG_data <- DAG_data %>%
  mutate(
    employmo_num = as.numeric(employmo),
    employfa_num = as.numeric(employfa),
    employmo_num = ifelse(employmo_num %in% c(3, 4), 0, employmo_num),
    employfa_num = ifelse(employfa_num %in% c(3, 4), 0, employfa_num),
    employmo_num = ifelse(employmo_num %in% c(1, 2), 3 - employmo_num, employmo_num),
    employfa_num = ifelse(employfa_num %in% c(1, 2), 3 - employfa_num, employfa_num)
  )

DAG_data <- DAG_data %>%
  mutate(
    employpa_num = pmax(employmo_num, employfa_num, na.rm = TRUE)
  )

employment_labels <- c(
  "0" = "Missing or unknown",
  "1" = "Unemployed",
  "2" = "Employed"
)

DAG_data <- DAG_data %>%
  mutate(
    parental_employment = factor(employpa_num, levels = 0:2, labels = employment_labels))


##### EDUCATION TYPE #####


DAG_data <- DAG_data %>%
  mutate(vleduc = as_factor(vleduc))


##### EDUCATIONAL NETWORK #####


DAG_data <- DAG_data %>%
  mutate(OWN = as_factor(OWN))


##### GENDER #####


DAG_data <- DAG_data %>%
  mutate(vlsbirth = as_factor(vlsbirth))


##### URBANICITY SCHOOL #####


DAG_data <- DAG_data %>%
  mutate(inhabitants_km2 = inhabitants_km2/100)


##### SLEEP DURATION #####


parse_time <- function(x) {
  x <- str_trim(x)
  case_when(
    str_detect(x, "No later than 20:00") ~ 20,
    str_detect(x, "No later than 5:00")  ~ 5,
    str_detect(x, "No later than 7:00")  ~ 7,
    str_detect(x, "or later") & str_detect(x, "02:00") ~ 2,
    str_detect(x, "or later") & str_detect(x, "9:30")  ~ 9.5,
    str_detect(x, "or later") & str_detect(x, "04:00") ~ 4,
    str_detect(x, "or later") & str_detect(x, "14:00") ~ 14,
    str_detect(x, ":") ~ {
      parts <- str_split_fixed(x, ":", 2)
      as.numeric(parts[,1]) + as.numeric(parts[,2]) / 60
    },
    TRUE ~ NA_real_
  )
}


parse_latency <- function(x) {
  x <- str_trim(x)
  case_when(
    str_detect(x, "Less") ~ 0.0833,
    str_detect(x, "5 - 15") ~ 0.1667,
    str_detect(x, "16 - 30") ~ 0.3833,
    str_detect(x, "31 - 45") ~ 0.6333,
    str_detect(x, "46 minutes - 1 hour") ~ 0.8833,
    str_detect(x, "1h01 - 1h15") ~ 1.1333,
    str_detect(x, "1h16 - 1h30") ~ 1.3833,
    str_detect(x, "1h31 - 1h45") ~ 1.6333,
    str_detect(x, "1h46 - 2h") ~ 1.8833,
    str_detect(x, "More") ~ 2.0,
    TRUE ~ NA_real_
  )
}


DAG_data <- DAG_data %>%
  mutate(vlsleep2 = as_factor(vlsleep2))

DAG_data <- DAG_data %>%
  mutate(vlsleep3 = as_factor(vlsleep3))

DAG_data <- DAG_data %>%
  mutate(wakesch = as_factor(wakesch))

DAG_data <- DAG_data %>%
  mutate(
    bed_time = parse_time(vlsleep2),
    sleep_latency = parse_latency(vlsleep3),
    wake_time = parse_time(wakesch),
    sleep_duration_school = (24 - bed_time - sleep_latency + wake_time) %% 24
  )


DAG_data <- DAG_data %>%
  mutate(vlsleep6 = as_factor(vlsleep6))

DAG_data <- DAG_data %>%
  mutate(vlsleep7 = as_factor(vlsleep7))

DAG_data <- DAG_data %>%
  mutate(wakewkend = as_factor(wakewkend))

DAG_data <- DAG_data %>%
  mutate(
    bed_time_wkend   = parse_time(vlsleep6),
    sleep_latency_wkend = parse_latency(vlsleep7),
    wake_time_wkend  = parse_time(wakewkend),
    sleep_duration_weekend = (24 - bed_time_wkend - sleep_latency_wkend + wake_time_wkend) %% 24
  )


DAG_data <- DAG_data %>%
  filter(
    between(sleep_duration_school, 3, 14),
    between(sleep_duration_weekend, 3, 14)
  )


##### SLEEP QUALITY #####


DAG_data <- DAG_data %>%
  mutate(vlslqua5 = 6 - vlslqua5)

DAG_data <- DAG_data %>%
  mutate(
    sleep_quality = rowMeans(select(., vlslqua1:vlslqua5), na.rm = TRUE)
  )


##### FAMILY AFFLUENCE SCALE #####


DAG_data <- DAG_data %>%
  mutate(
    family_affluence_scale = rowSums(across(fasfamcar:fasholidays), na.rm = TRUE) - 6
  )


#################################################


FINAL_DATA <- DAG_data %>% 
  select(
    schoolstart_minutes_past_8,
    sleep_quality,
    sleep_duration_school,
    sleep_duration_weekend,
    education_type = vleduc,
    urbanicity_school = inhabitants_km2,
    educational_network = OWN,
    school_poverty_level = OKI,
    gender = vlsbirth,
    age = Age,
    parental_education_level,
    parental_employment,
    family_affluence_scale,
    school_id = id2,
    class_id = id3,
  )


write_sav(FINAL_DATA, "FINAL_DATA.sav")


#################################################