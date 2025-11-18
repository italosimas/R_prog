library(tidyr)
library(dplyr)
library(lubridate)

tuesdata <- tidytuesdayR::tt_load(2021, week = 48)
escritor <- tuesdata[[1]]
diretor <- tuesdata[[2]]
episodios <- tuesdata[[3]]
imdb <- tuesdata[[4]]


imdb <- imdb %>% 
  mutate(air_date = sub("\\.", "", air_date)) %>%
  mutate(air_date = dmy(air_date))
glimpse(episodios)
glimpse(imdb)

#QuestãoA: Vê a quantidade de observações
diretor_escritorA <- diretor %>%
  inner_join(escritor,by = "story_number") %>%
  inner_join(episodios,by = "story_number")%>%
  filter(director == "Euros Lyn" & writer == "Steven Moffat" & type == "episode")

#QuestãoB
escritor_episodiosB <- escritor %>%
  inner_join(episodios,by ="story_number" ) %>%
  filter(writer == "Chris Chibnall" & year(first_aired) == 2020 & type == "episode")
resposta <- escritor_episodiosB %>% summarise(total = n())
resposta

#QuestãoC
escritor_episodiosC <- escritor %>%
  inner_join(episodios,by ="story_number" ) %>%
  filter(writer == "Peter Harness") %>%
  arrange(first_aired) %>%
  summarise(tempo = year(last(first_aired)) - year(first(first_aired)))

#QuestãoD
escritor_episodiosD <- escritor %>%
  inner_join(episodios,by ="story_number" ) %>%
  filter(writer == "Peter Harness") %>%
  arrange(first_aired)

#questãoE
escritor_episodiosE <- diretor %>%
  inner_join(episodios,by ="story_number" ) %>%
  filter(director == "Hettie MacDonald" & type == "episode" ) %>%
  summarise(media = mean(duration,na.rm = TRUE))
