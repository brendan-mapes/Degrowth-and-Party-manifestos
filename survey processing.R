### Degrowth and Party Manifestos
### Harmonised EU public opinion data processing
### Brendan Mapes

# load libraries

library(tidyverse)
library(haven)

# read in data

harm <- read_dta("harmonised_EB_2004-2021_v3-0-0.dta/harmonised_EB_2004-2021_v3-0-0.dta")

harm %>% distinct(country)

# some playin around

# in which country-years do people think that environmental policy should be 
# administered at the eu vs. national level?

harm %>%   
  group_by(year, country, a_13) %>% count() %>% 
  filter(!is.na(a_13)) %>% 
  ggplot(aes(x = year, y = n)) +
  geom_col() + 
  facet_grid(country~a_13)


# is environment important or no?

harm %>% 
  filter(!is.na(p_13)) %>%
  group_by(country, year, p_13) %>% 
  count() %>%
  pivot_wider(values_from = n, names_from = p_13) %>%
  mutate(pct_imp = `1`/sum(`1`+`2`)) %>% 
  ggplot(aes(x = year, y = pct_imp)) +
  geom_line() +
  facet_wrap(~country)

harm %>% 
  filter(country == 7, year > 2015) %>% View()


harm %>% 
  group_by(year, country) %>% 
  cor(x = p_13, y = lr)

library(rstatix)

harm %>% 
  filter(year == 2004) %>% 
  filter(!is.na(p_13), !is.na(lr)) %>% 
  group_by(country) %>% 
  cor_test(vars = c(p_13, lr), method = "spearman") %>% 
  arrange(cor)


harm






