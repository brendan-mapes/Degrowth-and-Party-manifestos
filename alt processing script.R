### alt processing script

# load libraries

library(tidyverse)
library(haven)
library(readxl)
library(stringi)

# read in data

# brm 12/2/2026 - API/website was down so the good folks at WZB sent me the bulk data instead. 

mp <- read_csv("MPDataset_MPDS2026a.csv")
clanglist <- read_excel("language search terms.xlsx")
corpus <- read_rds("data_corpus_2026-1.RDS") %>% as_tibble()

mp %>%
  mutate(edate = as.Date(edate, "%d/%m/%Y")) %>% 
  filter(edate>= "2010-01-01") %>%
  mutate(year = year(edate)) %>% 
  select(year, everything()) %>% 
  #filter(country %in% c(clanglist$country_id)) -> mp_filt # filter not picking up all countries
  filter(!eumember == 0) -> mp_filt

  
mp_filt %>% distinct(country)

mp %>% 
  mutate(edate = as.Date(edate, "%d/%m/%Y")) %>% 
  filter(edate>= "2010-01-01") %>%
  mutate(year = year(edate)) %>%
  ggplot(aes(x = year, y = countryname, group = countryname, fill = countryname)) +
  geom_tile() +
  facet_wrap(~eumember) +
  theme(legend.position = "none")

corpus %>% 
  mutate(year = str_sub(date, start = 1L, end = 4L)) %>% 
  select(year, everything()) %>%
  filter(party_id %in% c(mp_filt$party),
         year>=2010) -> corpus_filt

# get proportion of anti-growth parties over time

corpus %>% 
  mutate(year = str_sub(date, start = 1L, end = 4L)) %>% 
  mutate(year = as.numeric(year)) %>% 
  filter(year>=1980) %>% 
  mutate(ag = if_else(cmp_code == 416.1, "yes", "no")) %>%
  distinct(year, party_id, ag) %>% 
  group_by(year, ag) %>%
  count() %>% 
  filter(!is.na(ag)) %>% 
  ggplot(aes(x = year, y = n, group = ag, fill = ag)) +
  geom_col() +
  scale_fill_brewer(palette = "Paired") +
  theme_minimal() +
  labs(fill = "Anti-Growth?") +
  #scale_x_discrete(guide = guide_axis(angle = 45)) +
  ylab("Number of party manifestos
       ") +
  ggtitle("European Party Manifestos",
          "For (eventual) EU member states")

ggsave("Anti-growth manifestos over time.png", height = 5, width = 8, units = "in", dpi = "retina")
  

## tag degrowth subset of ag

# process keyword list

base_key <- c("degrowth|de-growth|postgrowth|post-growth")
clanglist %>% 
  pivot_longer(term_1:term_8, names_to = "drop", values_to = "term") %>% 
  distinct(term) %>% 
  filter(!is.na(term)) -> clanginter

# brm 12/8/2026 - incorporate the latin version below into the workflow

clanginter %>% 
  mutate(term_latin = stri_trans_general(term, "Any-Latin; Latin-ASCII")) -> clanginter

c(clanginter$term) %>% paste(., collapse = "|") -> lang_key

paste(c(base_key, lang_key), collapse = "|") -> combined_key

# tag data

corpus_filt %>% 
  mutate(ag = if_else(cmp_code == 416.1, "yes", "no")) %>% 
  mutate(dgpg = if_else(
    grepl(combined_key, text, ignore.case = T)|
    grepl(combined_key, text_en, ignore.case = T), "yes", "no")) %>% 
  filter(ag == "yes") -> corpus_dg

corpus_dg %>% write_csv("corpus_dg.csv")

# add dg parties

corpus_filt %>% 
  mutate(party_type = if_else(cmp_code == 416.1, "anti-growth", "no")) %>%
  mutate(party_type = case_when(
    cmp_code == 416.1 ~ "Anti-growth",
    grepl(combined_key, text, ignore.case = T)|
    grepl(combined_key, text_en, ignore.case = T) ~ "De-growth",
    .default = "Neither"
  )) %>% 
  distinct(year, party_id, party_type) %>% 
  group_by(year, party_type) %>%
  count() %>% 
  filter(!is.na(party_type)) %>% 
  mutate(party_type = factor(party_type, levels = c("Neither", "Anti-growth", "De-growth"))) -> fig1

fig1 %>% 
  ggplot(aes(x = year, y = n, group = party_type, fill = party_type)) +
  geom_col() +
  scale_fill_brewer(palette = "Paired") +
  theme_minimal() +
  labs(fill = "Party Type") +
  ylab("Number of Parties") +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  ggtitle("EU member State Political Parties",
          "By orientation")

ggsave("degrowth and antigrowth manifestos over time.png", height = 5, width = 8, units = "in", dpi = "retina")


# get n 

corpus_filt %>% 
  distinct(filename)

# 898

corpus_filt %>% 
  write_csv("corpus_filt.csv")










