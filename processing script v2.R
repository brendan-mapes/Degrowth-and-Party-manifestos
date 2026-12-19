### POLI 7450 
## new scripting for POLI 7450

# load libraries

library(tidyverse)
library(readxl)
library(haven)
library(countrycode)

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
      grepl(combined_key, text_en, ignore.case = T), "yes", "no"))


