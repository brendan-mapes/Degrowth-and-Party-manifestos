### Degrowth and Party Manifestos
### Data processing script

# load libraries

library(tidyverse)
library(manifestoR)

# set api key
# NOTE: an API key is required to run manifestoR functions. API key should be saved in a text file and
# should not be published in a public repo.

mp_setapikey("C:\\Users\\mapes\\OneDrive\\Desktop\\UIowa\\Projects\\API Keys\\manifestoR api key.txt")

# download manifestoR dataset

mp <- mp_maindataset()

# create country name list

countries <- as.list(mp %>% distinct(countryname))

# test download

ne <- mp_corpus(countryname == "Netherlands" & edate > as.Date("2000-01-01"))

head(content(ne[[1]]))

ne <- mp_corpus_df_bilingual(countryname == "Netherlands" & edate > as.Date("2000-01-01"))

test <- mp_corpus_df_bilingual(countryname %in% c(countries$countryname) & 
                                 edate > as.Date("2015-01-01"))


test %>% 
  mutate(text_en = str_replace_all(text_en, "[[:punct:]]", "")) %>% 
  mutate(dg = if_else(grepl("degrowth|de-growth|postgrowth|post growth|post-growth", text_en, ignore.case = T),1,0)) %>% 
  filter(dg == 1) %>% View()







