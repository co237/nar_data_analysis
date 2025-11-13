
# American Community Survey
## 2000-2023 samples, including OWNERSHP, MOVEDIN, AGE, RELATE (HoHs only)



library(Hmisc)
ddi <- read_ipums_ddi("usa_00054.xml")
home_data <- read_ipums_micro(ddi)

median_age <- home_data %>%
  filter(MOVEDIN == 1, 
         AGE >0) %>%
  group_by(YEAR) %>%
  summarise(median_age = wtd.quantile(AGE, weights = PERWT, probs = 0.5))


ggplot(data = median_age, aes(x = YEAR, y = median_age))+
  geom_line() +
  labs(
    title = "Median age of homebuyers in the American Community Survey",
    subtitle = "Median age of heads of households who 1) are homeowners and 2) moved into\ntheir home within the last year",
    x = NULL,
    y = NULL,
    caption = "Source: ACS 2000-2023"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 16),
    plot.caption = element_text(color = "gray40", size = 11),
    panel.grid.minor = element_blank()
  )


### AHS

# Load PUF files for 2011-2023
ahs_2001 <- read.csv("AHS 2001 National PUF v2.0 CSV/household.csv")
ahs_2003<- read.csv("AHS 2003 National PUF v2.0 CSV/household.csv")
ahs_2005<- read.csv("AHS 2005 National PUF v2.0 CSV/household.csv")
ahs_2007<- read.csv("AHS 2007 National PUF v2.0 CSV/household.csv")
ahs_2009 <- read.csv("AHS 2009 National PUF v2.0 CSV/household.csv") 
ahs_2011<- read.csv("AHS 2011 National PUF v3.0 CSV/household.csv")
ahs_2013<- read.csv("AHS 2013 National PUF v2.0 CSV/household.csv")
ahs_2015<- read.csv("AHS 2015 National PUF v3.1 CSV/household.csv")
ahs_2017<- read.csv("AHS 2017 National PUF v3.1 CSV/household.csv")
ahs_2019<- read.csv("AHS 2019 National PUF v1.1 CSV/household.csv")
ahs_2021<- read.csv("AHS 2021 National PUF v1.0 CSV/household.csv")
ahs_2023<- read.csv("AHS 2023 National PUF v1.1 CSV/household.csv")

# Filter for recent buyers in each year

recent_buyers_01 <- ahs_2001 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2000:2001),
         HHAGE >0)
recent_buyers_03 <- ahs_2003 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2002:2003),
         HHAGE >0)

recent_buyers_05 <- ahs_2005 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2004:2005),
         HHAGE >0)

recent_buyers_07 <- ahs_2007 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2006:2007),
         HHAGE >0)

recent_buyers_09 <- ahs_2009 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2008:2009),
         HHAGE >0)

recent_buyers_11 <- ahs_2011 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2010:2011),
         HHAGE >0)
recent_buyers_13<- ahs_2013 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2012:2013),
         HHAGE >0)
recent_buyers_15 <- ahs_2015 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2014:2015),
         HHAGE >0)
recent_buyers_17 <- ahs_2017 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2016:2017),
         HHAGE >0)
recent_buyers_19 <- ahs_2019 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2018:2019),
         HHAGE >0)
recent_buyers_21 <- ahs_2021 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2020:2021),
         HHAGE >0)
recent_buyers_23 <- ahs_2023 %>%
  filter(TENURE =="'1'",
         HHMOVE %in% c(2022:2023),
         HHAGE !=-6)

# edit earlier years
recent_buyers_01 <- recent_buyers_01 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)
recent_buyers_03 <- recent_buyers_03 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)
recent_buyers_05 <- recent_buyers_05 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)
recent_buyers_07 <- recent_buyers_07 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)
recent_buyers_09 <- recent_buyers_09 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)
recent_buyers_11 <- recent_buyers_11 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)
recent_buyers_13 <- recent_buyers_13 %>%
  rename(FIRSTHOME = FRSTHO,
         WEIGHT = WGT90GEO)


# First-time buyers
short_01 <- recent_buyers_01 %>% mutate(year = 2001)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_03 <- recent_buyers_03 %>% mutate(year = 2003)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_05 <- recent_buyers_05 %>% mutate(year = 2005)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_07 <- recent_buyers_07 %>% mutate(year = 2007)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_09 <- recent_buyers_09 %>% mutate(year = 2009)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_11 <- recent_buyers_11 %>% mutate(year = 2011)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_13 <- recent_buyers_13 %>% mutate(year = 2013)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_15 <- recent_buyers_15 %>% mutate(year = 2015)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_17 <- recent_buyers_17 %>% mutate(year = 2017)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_19 <- recent_buyers_19 %>% mutate(year = 2019)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_21 <- recent_buyers_21 %>% mutate(year = 2021)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)
short_23 <- recent_buyers_23 %>% mutate(year = 2023)%>% select(year,HHAGE, WEIGHT, HHMOVE, FIRSTHOME)

recent_buyers_00_23 <- rbind(short_01, short_03, short_05, short_07, short_09, short_11, short_13,short_15, short_17, short_19, short_21, short_23)

median_age_ahs <- recent_buyers_00_23 %>%
  mutate(years_in_home = year - HHMOVE,
         age = HHAGE - years_in_home) %>%
  group_by(HHMOVE) %>%
  summarise(median_age = wtd.quantile(age, weights = WEIGHT, probs = 0.5))

median_age_first <- recent_buyers_00_23 %>%
  filter(FIRSTHOME == "'1'" & year >2014 | FIRSTHOME == "'2'" & year <2014) %>%
  mutate(years_in_home = year - HHMOVE,
         age = HHAGE - years_in_home) %>%
  group_by(HHMOVE) %>%
  summarise(median_age = wtd.quantile(age, weights = WEIGHT, probs = 0.5))


# combine datasets

## rename variables
median_age <- median_age %>%
  rename(median_age_acs = median_age)
median_age_ahs <- median_age_ahs %>%
  rename(median_age_ahs = median_age)
median_age_first <- median_age_first %>%
  rename(median_first_time = median_age)

median_age_combined <- left_join(median_age, median_age_ahs, by = c("YEAR" = "HHMOVE"))
median_age_combined <- left_join(median_age_combined, median_age_first, by = c("YEAR" = "HHMOVE"))



ggplot(median_age_combined, aes(x = YEAR)) +
  geom_line(aes(y = median_age_acs, color = "Median buyer (ACS)"), linewidth = 1.1) +
  geom_line(aes(y = median_age_ahs, color = "Median buyer (AHS)"), linewidth = 1.1) +
  geom_line(aes(y = median_first_time, color = "First-time buyer (AHS)"), linewidth = 1.1) +
  scale_color_manual(
    name = NULL,
    values = c("Median buyer (ACS)" = "#1f77b4", "Median buyer (AHS)" = "#ff7f0e","First-time buyer (AHS)" = "#2ca02c")) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Homebuyer ages in the American Community Survey and\nAmerican Housing Survey, 2000-2023",
    subtitle = NULL,
    x = NULL,
    y = NULL,
    caption = "AHS and ACS, 2000-2023"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    plot.title = element_text(face = "bold", size = 16),
    plot.caption = element_text(color = "gray40", size = 11),
    panel.grid.minor = element_blank()
  )

