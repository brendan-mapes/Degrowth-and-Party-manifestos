### Brendan mapes
### University of Iowa
### degrowth and party manifestos

# load libraries

library(tidyverse)
library(readxl)
library(haven)
library(countrycode)

# read in data

mig <- read_rds("ZA9070_v1-1-0.rds")

mig %>% View()

# clean dataset to remove spss_haven_labelled columns

mig %>% 
  mutate(across(c(g_cc_worr:g_rw_pers), \(x) as.numeric(x)))

# read in code list

i4ng_codes <- read_excel("Infra4NextGen Variable Database.xlsx",
                         sheet = "taken vars")

i4ng_codes %>% colnames()


# mig

mig %>% colnames()


### ok good can just use mig here

# first thing to do - make some comparative plots of the portion of people that say they think that economic growth always harms
# the environment, but don't want to prioritize environmental over economic growth


mig %>%
  mutate(
    pg_pe = if_else(as.integer(g_ee_impa == 1|2) & as.integer(g_ee_prot == 1), 1, 0),
    pg_ae = if_else(as.integer(g_ee_impa == 1|2) & as.integer(g_ee_prot == 2), 1, 0),
    ag_pe = if_else(as.integer(g_ee_impa == 4|5) & as.integer(g_ee_prot == 1), 1, 0),
    ag_ae = if_else(as.integer(g_ee_impa == 1|2) & as.integer(g_ee_prot == 2), 1, 0)) %>% 
  group_by(country_I4NG, year) %>% 
  summarise(pg_pe = mean(pg_pe, na.rm = T),
            pg_ae = mean(pg_ae, na.rm = T),
            ag_pe = mean(ag_pe, na.rm = T),
            ag_ae = mean(ag_ae, na.rm = T)) -> desc_pan1


desc_pan1 %>% 
  pivot_longer(pg_pe:ag_ae, names_to = "sentiment_indicator", values_to = "val") %>% 
  ggplot(aes(x = year, y = val, group = sentiment_indicator, color = sentiment_indicator)) +
  geom_line() +
  geom_point() +
  facet_wrap(~country_I4NG)

mig %>% 
  mutate(g_ee_impa = if_else(g_ee_impa == -99, NA, g_ee_impa),
         g_ee_prot = if_else(g_ee_prot == -99, NA, g_ee_prot)) %>% 
  group_by(year) %>% 
  mutate()
  summarise(g_ee_impa = mean(g_ee_impa, na.rm = T),
            g_ee_prot = mean(g_ee_prot, na.rm = T)) %>%
  pivot_longer(g_ee_impa:g_ee_prot, names_to = "var", values_to = "val") %>% 
  ggplot(aes(x = year, y = val, group = var, color = var)) +
  geom_line() +
  geom_point() 
  #facet_wrap(~country_I4NG)



mig %>% 
  select(country_I4NG, caseID_I4NG, survey, year, w1_design, w2_poststr, w3_combined, g_ee_impa, g_ee_prot) %>% 
  filter(year>=2010) %>% 
  mutate(g_ee_impa = if_else(g_ee_impa == -99| g_ee_impa == -9, NA, g_ee_impa),
         g_ee_prot = if_else(g_ee_prot == -99|g_ee_prot == -9, NA, g_ee_prot)) -> mig_filt


#### initial analysis

## join data

mig_filt$country <- countrycode(mig_filt$country_I4NG, origin = "iso2c", destination = "country.name")

mig_filt %>% 
  mutate(country = if_else(country_I4NG == "GB_UK", "UK", country)) %>% 
  filter(!is.na(country)) -> mig_filt_clean

# produce count panel version of mig_filt

# brm 12/8/2026 - this was dumb... need the within-country variation to drive the model

# mig_filt_clean %>% 
#   select(-g_ee_prot) %>% 
#   group_by(country, year) %>% 
#   count(g_ee_impa) %>% 
#   ungroup() %>% 
#   filter(!is.na(g_ee_impa)) %>% 
#   pivot_wider(names_from = g_ee_impa, values_from = n) %>% 
#   mutate(econ_harm = (`1`+`2`)/ (`1` +`2` +`3` +`4` +`5`)) %>% 
#   rowwise() %>% 
#   mutate(max_cat = names(pick(`1`:`5`))[which.max(c_across(`1`:`5`))]) %>% 
#   select(-c(`1`:`5`)) -> impact
# 
# 
# 
# mig_filt_clean %>% 
#   select(-g_ee_impa) %>% 
#   group_by(country, year) %>% 
#   count(g_ee_prot) %>% 
#   ungroup() %>% 
#   filter(!is.na(g_ee_prot)) %>% 
#   pivot_wider(names_from = g_ee_prot, values_from = n) %>% 
#   rename("envi" = `1`,
#          "econ" = `2`) %>% 
#   select(-`3`) %>% 
#   mutate(envi_support = envi/(envi+econ)) -> prot

# create degrowth-tagged panel

corpus_filt %>% 
  mutate(ag = if_else(cmp_code == 416.1, "yes", "no")) %>% 
  mutate(dgpg = if_else(
    grepl(combined_key, text, ignore.case = T)|
      grepl(combined_key, text_en, ignore.case = T), "yes", "no")) -> corp_dg

# create panel of whether an anti-growth manifesto introduced, and whether a dgpg manifesto introduced

corp_dg %>% 
  mutate(
    dgpg_n = case_when(
      dgpg == "no" ~ 0,
      dgpg == "yes" ~ 1,
      .default = NA),
    ag_n = case_when(
      ag == "no" ~ 0,
      ag == "yes" ~ 1,
      .default = NA
    )) %>% 
  group_by(year, party_id) %>% 
  summarise(ag = if_else(mean(ag_n, na.rm = T)>0, 1, 0),
            dgpg = if_else(mean(dgpg_n, na.rm = T)>0, 1, 0)) -> party_dgpg

mp_filt %>% 
  mutate(party = as.character(party)) %>% 
  left_join(party_dgpg %>% mutate(year = as.numeric(year)), by = c("year" = "year", "party" = "party_id")) -> mp_joined

# clean countries

mp_joined$country <- countrycode(mp_joined$countryname, origin = "country.name", destination = "country.name")

# get econ growth

library(WDI)

gdp_data <- WDI(
  country = "all",                       
  indicator = c(
    gdp_current = "NY.GDP.MKTP.CD",      # GDP (current US$)
    gdp_constant = "NY.GDP.MKTP.KD",     # GDP (constant 2015 US$)
    gdp_pc_current = "NY.GDP.PCAP.CD",   # GDP per capita (current US$)
    gdp_pc_constant = "NY.GDP.PCAP.KD"   # GDP per capita (constant 2015 US$)
  ),
  start = 2010,
  end = 2025,
  extra = TRUE                           
)


countries_only <- subset(gdp_data, region != "Aggregates") %>% as_tibble()

countries_only$country <- countrycode(countries_only$country, origin = "country.name", destination = "country.name")


# join to mig

# mp_joined %>% 
#   left_join(prot %>% mutate(year = as.numeric(year))) %>% 
#   left_join(impact %>% mutate(year = as.numeric(year))) %>% 
#   left_join(countries_only %>% select(country, year, gdp_pc_constant)) -> joined

# # linear interpolation of support variables
# 
# library(zoo)

# brm 12/9/2026 - need to fix this join below.

mp_joined %>% 
  left_join(mig_filt_clean %>% mutate(year = as.numeric(year)), by = c("country" = "country", "year" = "year")) %>%
  left_join(countries_only %>% select(country, year, gdp_pc_constant)) %>% 
  mutate(g_ee_prot = if_else(g_ee_prot == 3, NA, g_ee_prot))-> joined_new


#### modeling - logit first

# let's take this approach for now. Estimate a model with 2010 data. Then estimate the same model with 2020 data and compare across

# ag

impa_2010 <- joined_new %>% filter(year == 2010)
impa_2020 <- joined_new %>% filter(year == 2020)

library(fixest)

m2010_dgpg <- feglm(dgpg ~ 
                      g_ee_impa +
                      pervote +
                      rile +
                      welfare +
                      totseats,
            data = impa_2010 %>% mutate(g_ee_impa = 6-g_ee_impa), 
            vcov = ~country,
            family = binomial(link = "logit"))

summary(m2010_dgpg)

fixest_data(m2010_dgpg, sample = "estimation") %>% distinct(country)

# 

m2010_dgpg_a <- feglm(dgpg ~ 
                      g_ee_impa +
                      pervote*rile +
                      rile +
                      welfare +
                      totseats,
                    data = impa_2010 %>% mutate(g_ee_impa = 6-g_ee_impa), 
                    family = binomial(link = "logit"))

summary(m2010_dgpg_a)


library(marginaleffects)

## ok fuck it start with this and then move forward later

library(broom)

# exponentiate coefficient first

coef_data <- tidy(m2010_dgpg, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    estimate = exp(estimate),
    conf.low = exp(conf.low),
    conf.high = exp(conf.high)
  )

# coef plot

ggplot(coef_data, aes(x = estimate, y = reorder(term, estimate))) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.2) +
  geom_point(size = 3) +
  labs(
    title = "Predictors of Degrowth Manifesto Adoption (2010)",
    x = "Logit Coefficient (95% CI)",
    y = NULL
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text = element_text(size = 11)
  )

library(modelsummary)

cm <- c(
  "pervote" = "Percentage vote share election",
  "totseats"           = "Party Seats in Parliament",
  "welfare"           = "Welfare orientation",
  "rile" = "Right-Left (Right higher)",
  "g_ee_impa" = "Economic Impact"
)

modelplot(
  m2010_dgpg,
  exponentiate = TRUE,
  coef_map = cm,
  coef_omit = "Intercept"
) +
  theme_minimal() +
  labs(
    title = "Degrowth Manifesto Orientation",
    subtitle = "DV = Adoption of Degrowth Manifesto",
    x = "Odds Ratio (95% CI)",
    y = NULL
  ) +
  geom_vline(xintercept = 1, linetype = "dashed")

ggsave("m1.png", height = 6, width = 6, units = "in", dpi = "retina", bg = "white")



m2020_dgpg <- feglm(dgpg ~ 
                      g_ee_impa +
                      rile +
                      welfare +
                      totseats,
                    data = impa_2020, 
                    family = binomial(link = "logit"))

summary(m2020_dgpg)

model <- glm(y ~ x1 + x2 + factor(group), 
             data = df, 
             family = binomial(link = "logit"))



