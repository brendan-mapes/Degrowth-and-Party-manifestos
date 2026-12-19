### POLI 7450 
## new scripting for POLI 7450

# load libraries

library(tidyverse)
library(readxl)
library(haven)
library(countrycode)
library(gt)
library(gtsummary)
library(flextable)
library(GJRM)
library(modelsummary)
library(VGAM)

# read in data

mig <- read_rds("ZA9070_v1-1-0.rds")

# clean dataset to remove spss_haven_labelled columns

mig %>% 
  mutate(across(c(g_cc_worr:g_rw_pers), \(x) as.numeric(x)))


#### Stage 1
# run a few bivariate probit specifications in order to observe the correlation in the errors

library(GJRM)

corpus_filt %>% colnames()

corpus_filt %>% 
  filter(cmp_code == 416.1) %>% 
  distinct(year, party_id) %>% 
  mutate(growth_pos = "anti") -> ag

corpus_filt %>% 
  distinct(year, party_id) %>% 
  left_join(ag) %>%
  arrange(party_id, year) %>% 
  mutate(growth_pos = if_else(is.na(growth_pos), "pro", growth_pos)) %>% 
  group_by(year, growth_pos) %>% 
  count() %>% 
  ggplot(aes(x = year, y = n, fill = growth_pos, group = growth_pos)) +
  geom_col(position = "stack") +
  theme_minimal() +
  ylab("Count of Party Manifestos") +
  xlab("Year") +
  scale_fill_brewer(palette = "Paired", direction = -1) +
  labs(fill = "Growth Position")

ggsave("pro_anti_growth_MARPOR_bar.png", height = 4, width = 6, units = "in", dpi = "retina", bg = "white")
  

# make degrowth graph

clanglist <- read_excel("language search terms.xlsx")

base_key <- c("degrowth|de-growth|postgrowth|post-growth")
clanglist %>% 
  pivot_longer(term_1:term_8, names_to = "drop", values_to = "term") %>% 
  distinct(term) %>% 
  filter(!is.na(term)) -> clanginter

# brm 12/8/2026 - incorporate the latin version below into the workflow

library(stringi)

clanginter %>% 
  mutate(term_latin = stri_trans_general(term, "Any-Latin; Latin-ASCII")) -> clanginter

c(clanginter$term) %>% paste(., collapse = "|") -> lang_key

paste(c(base_key, lang_key), collapse = "|") -> combined_key

corpus_filt %>% 
  mutate(text = stri_trans_general(text, "Any-Latin; Latin-ASCII")) %>% 
  mutate(dg = if_else(
    grepl(combined_key, text, ignore.case = T)|
      grepl(combined_key, text_en, ignore.case = T), "yes", "no")) -> corp_dg 

corp_dg %>% 
  filter(dg == "yes") %>% 
  distinct(year, party_id) %>% 
  mutate(dg = "yes") -> dg_key

corpus_filt %>% 
  distinct(year, party_id) %>% 
  left_join(dg_key) %>% 
  left_join(ag) %>% 
  mutate(dg = if_else(is.na(dg), "no", dg)) %>% 
  mutate(growth_pos = if_else(is.na(growth_pos), "pro", growth_pos)) %>% 
  mutate(
    growth_pos_clean = case_when(
      growth_pos == "anti" & dg == "no" ~ "anti-growth",
      growth_pos == "anti" & dg == "yes" ~ "de-growth",
      .default = "pro-growth"
    )) -> dgag_key

dgag_key %>% filter(growth_pos_clean == "de-growth") -> dg_list

dgag_key %>% 
  group_by(year, growth_pos_clean) %>%
  count() %>% 
  ggplot(aes(x = year, y = n, fill = growth_pos_clean, group = growth_pos_clean)) +
  geom_col(position = "stack") +
  theme_minimal() +
  ylab("Count of Party Manifestos") +
  xlab("Year") +
  scale_fill_manual(values = c("#1F78B4", "#FF7F00", "#A6CEE3")) + 
  labs(fill = "Growth Position")
  
ggsave("de_pro_anti_growth_MARPOR_bar.png", height = 4, width = 6, units = "in", dpi = "retina", bg = "white")


# output table of multilingual growth terms

dg_terms <- read_excel("language search terms.xlsx")

dg_terms %>% 
  unite(col = "degrowth terms", term_1, term_2, term_3, term_4, sep = "; ", na.rm = T) %>% 
  select(-c(country_id, term_5:term_8)) %>% 
  gt() %>% 
  tab_header(title = "Degrowth Search Terms by Country Context",
             subtitle = "For MARPOR manifesto classification coding") %>% 
  gtsave("search table.docx")
  
## get the list of parties and their countries that are explicitly degrowth

corpus_filt %>% 
  left_join(dg_list) %>% 
  filter(growth_pos_clean == "de-growth") %>% 
  distinct(year, party_id, growth_pos_clean) -> filt_key


mp <- read_csv("MPDataset_MPDS2026a.csv")

mp %>%
  distinct(countryname, party, partyname) %>% 
  left_join(filt_key, by = c("party" = "party_id")) %>% 
  filter(!is.na(growth_pos_clean)) -> dg_party_list


#### analysis

### going to run with ISSP vars on earth's population limit and whether economic growth always harms the environment

dg_party_list

mig %>% 
  filter(country_source %in% c("BG", "ES", "PT", "SK"),
         str_sub(country_year, start = -4L, end = -1L) == "2010",
         survey == "ISSP") %>% 
  filter(!is.na(g_ep_popu),
         !is.na(g_ee_impa)) -> mig_filt



# first step - cross-tab of popu and impa (1 = agree strongly for each)

mig_filt %>% 
  group_by(country_source) %>% 
  tbl_cross(row = g_ep_popu, 
            col = g_ee_impa) 
  
mig_filt %>% 
  tbl_strata(
    strata = country_source,
    .tbl_fun = ~ .x %>%
      tbl_cross(
        row = g_ep_popu,
        col = g_ee_impa
      )
  )

mig_filt %>% 
  tbl_strata(
    strata = country_source,
    .tbl_fun = ~ .x %>%
      tbl_cross(
        row = g_ep_popu,
        col = g_ee_impa
      ),
    .combine_with = "tbl_stack"
  ) -> ct_country

ct_country  %>% 
  gtsummary::as_flex_table()  %>% 
  flextable::save_as_docx(path = "strata_table.docx")




### recode mig data - maybe start by coding the opinion positions as 
# degrowth/not-degrowth on each item and run a bivariate probit using the other survey items as predictors for 
# both responses to see if they share error correlation. Separately for each country


mig_filt %>% 
  mutate(
    degrowth_impa = case_when(g_ee_impa %in% c(1,2) ~ 1, .default = 0),
    degrowth_popu = case_when(g_ep_popu %in% c(4,5) ~ 1, .default = 0)
  ) %>% 
  mutate( # reverse polarity of several variables to ease interpretation
    g_ep_effe = 6-g_ep_effe,
    g_ee_taxi = 6-g_ee_taxi,
    g_rw_memb = if_else(g_rw_memb == 1, 1, 0)
  ) -> df1


# model 1


eq1 <- degrowth_impa ~ g_ep_clai + g_ep_effe + g_ep_impo + g_ee_taxi + g_rw_memb + factor(country_I4NG)
eq2 <- degrowth_popu ~ g_ep_clai + g_ep_effe + g_ep_impo + g_ee_taxi + g_rw_memb + factor(country_I4NG)

m1 <- gjrm(
  formula = list(eq1, eq2),
  data = df1,
  model = "B",
  margins = c("probit", "probit")
)

summary(m1)

get_estimates(m1)


m1_sum <- summary(m1)

m1_sum$theta
m1_sum$CItheta

modelsummary(
  m1,
  shape = term + statistic ~ component,
  stars = TRUE,
  coef_rename = c(
    "g_ep_clai" = "Envi. claims accurate",
    "g_ep_effe" = "Envi. affects my life",
    "g_ep_impo" = "Envi. protection important",
    "g_ee_taxi" = "Will pay to protect envi.",
    "g_rw_memb" = "Member of Envi. group",
    "(Intercept)" = "Constant"
  ),
  group_map = c(
    "Equation1" = "Econ. growth has Envi. Impact",
    "Equation2" = "Pop. growth not a threat"
  ),
  gof_map = c("nobs", "AIC", "BIC", "logLik"),
  coef_omit = "country_I4NG|factor\\(country_I4NG\\)",
  add_rows = data.frame(
    term = "Error correlation (rho)",
    `Outcome 1` = sprintf("%.3f", m1_sum$theta),
    `Outcome 2` = ""
  )
)

## coefficient plot of results

est <- get_estimates(m1)

ggplot(
  est %>% 
    filter(!grepl("factor", term)) %>% 
    mutate(component = if_else(component == "Equation1", "Econ Growth Harms Environment", "Population Growth not a Threat")),
  aes(
    x = estimate,
    y = term,
    color = component
  )
) +
  geom_point(position = position_dodge(width = 0.5)) +
  geom_errorbarh(
    aes(xmin = conf.low, xmax = conf.high),
    height = 0.2,
    position = position_dodge(width = 0.5)
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Probit Coefficient Estimate",
    y = NULL,
    color = "Equation"
  ) +
  theme_minimal() +
  labs(caption = "Model rho = -0.196 / Country-fixed effects used") +
  theme(plot.caption.position = "plot",
        legend.position = "top") +
  labs(color = "Equation")

