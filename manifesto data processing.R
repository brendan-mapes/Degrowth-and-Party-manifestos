### Degrowth and Party Manifestos
### Data processing script

# load libraries

library(tidyverse)
library(manifestoR)
library(tidytext)

# set api key
# NOTE: an API key is required to run manifestoR functions. API key should be saved in a text file and
# should not be published in a public repo.

mp_setapikey("C:\\Users\\mapes\\OneDrive\\Desktop\\UIowa\\Projects\\API Keys\\manifestoR api key.txt")

# download manifestoR dataset

mp <- mp_maindataset()

# brm 12/2/2026 - API/website was down so the good folks at WZB sent me the bulk data instead. 

mp <- read_csv("MPDataset_MPDS2026a.csv")

# create country name list

countries <- as.list(mp %>% distinct(countryname))

# test download

ne <- mp_corpus(countryname == "Netherlands" & edate > as.Date("2000-01-01"))

head(content(ne[[1]])) %>% 

ne <- mp_corpus_df_bilingual(countryname == "Netherlands" & edate > as.Date("2000-01-01"))


# download every country after 2015

mp_main <- mp_corpus_df_bilingual(countryname %in% c(countries$countryname) & 
                                 edate > as.Date("2015-01-01"))

mp_main %>% write_csv("manifestos post-2015.csv")

mp_main <- read_csv("manifestos post-2015.csv")

mp_main %>% 
  mutate(text_en = str_replace_all(text_en, "[[:punct:]]", "")) %>% 
  mutate(dg = if_else(grepl("degrowth|de-growth|postgrowth|post growth|post-growth", text_en, ignore.case = T),1,0)) %>%
  mutate(ag = if_else(cmp_code == 416.1, 1, 0)) -> mp_ext

mp_ext %>% filter(ag == 1) -> retrieve_frame

retrieve_frame %>% 
  distinct(party)

# so some 100 anti-growth party manifestos to retrieve

ag_ext <- mp_corpus(retrieve_frame, translation = "en")

ag_ext %>% tidy() -> ag_tidy

# flag degrowth

ag_tidy %>% 
  mutate(text = str_replace_all(text, "[[:punct:]]", "")) %>%
  mutate(degrowth = if_else(grepl("degrowth|de-growth", text, ignore.case = T), 1, 0)) %>% 
  filter(degrowth == 1)

### hmmm getting different degrowth flags for the different retrieval methods. Maybe try to retrieve all first instead

mp_ext -> retrieve_all

all_ext <- mp_corpus(retrieve_all)

all_ext_en <- mp_corpus(retrieve_all, translation = "en")

all_ext_en %>% 
  tidy() %>%
  rename("text_eng" = "text") -> all_ext_en

all_ext %>% 
  tidy() %>%
  left_join(all_ext_en) -> joined_mp

degrowth_string <- c("degrowth|de-growth|postgrowth|post growth|post-growth|Décroissance|Decroissance|decrecimiento|Decrescita|Postwachstum|Entwachsen")

# define search strings

base <-  c("degrowth|de-growth|postgrowth|post growth|post-growth")

french <- c("Decroissance")
spanish <- c("decrecimiento")
italian <- c("Decrescita")
swedish <- c("nerväxtstudier|nervaxtstudier")
portuguese <- c("Decrescimento")
greek <- c("Apoanáptyxi|Apoanaptyxi|Apomegéthynsi|Apomegethynsi")
#norwegian <- c("Vekstfri") - taking this out, norway does not appear in harmonized EU data after the early 1990s
finnish <- c("Kohtuus") # maybe? this translates to "equity" so need to double-check these
german <- c("Postwachstum|Wachstumsrücknahme")


combined <- paste(base, french, spanish, italian, swedish, portuguese, greek, norwegian, finnish, sep = "|")


joined_mp %>% 
  mutate(degrowth = case_when(
    grepl(combined, text, ignore.case = T) ~ 1,
    grepl(combined, text_eng, ignore.case = T) ~ 1,
    grepl(combined, title, ignore.case = T) ~ 1,
    .default = 0)
  ) -> joined_dg

joined_dg %>% 
  filter(degrowth == 1)
  


### To do: 
# compare some cases of researched degrowth manifestos against cmp data
# figure out a way to process the actual party platform

### some summary statistics







