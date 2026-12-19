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
  filter(country_source %in% c("BG", "ES", "PT", "BE", "SK")) %>% 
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


## look at a faceted scatterplot



### 








