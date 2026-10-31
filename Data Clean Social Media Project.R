#install.packages("tidyverse")
#install.packages("janitor")
#install.packages("rvest")
library(tidyverse)
library(janitor)
library(rvest)
#webpage1 <- read_html("https://www.pewresearch.org/short-reads/2024/02/07/many-americans-find-value-in-getting-news-on-social-media-but-concerns-about-inaccuracy-have-risen/")
#webpage2 <- read_html("https://www.statista.com/chart/28490/news-consumption-on-social-media/")
raw_likes <- tibble(
  aspect = c("The convenience", "The speed", "Interacting with people", "It's up to date", "Content or format", "Variety of sources/stories", "It keeps me informed", "I can tailor it to my interests", "Other", "I don't like anything", "I don't know/No answer"),
  pew2023 = c(20, 9, 6, 5, 5, 5, 4, 3, 4, 7, 32))
raw_dislikes <- tibble(
  aspect = c("It's inaccurate", "The news is low quality", "It's biased/too political", 
             "The way people behave", "The platform is hard to use", "Censorship*", 
             "Other", "I don't dislike anything", "I don't know/No answer"),
  pew2018 = c(31, 8, 11, 8, 3, NA, 5, 4, 27),
  pew2023 = c(40, 10, 6, 5, 3, 1, 3, 4, 31))
raw_preferences <- tibble(
  information_type = c("The most in-depth information about an issue or event","The basic facts about an issue or event", "Up-to-date information about an event as it is happening", "Information about how an issue or event impacts me","Opinions or takes on an issue or event"),
  News_Outlets = c(45, 39, 34, 31, 22),
  Social_Media = c(11, 14, 21, 15, 22),
  Both_Same = c(34, 40, 38, 45, 42),
  Neither = c(8, 7, 5, 9, 13))
clean_dislikes <- raw_dislikes %>%
  mutate(aspect = ifelse(aspect == "Censorship*", "Censorship", aspect),diff_2018_2023 = pew2023 - pew2018)
clean_preferences <- raw_preferences %>%
  pivot_longer(cols = c(News_Outlets, Social_Media, Both_Same, Neither),names_to = "preferred_source",values_to = "percentage")
plot_data <- clean_preferences %>%
  filter(preferred_source %in% c("News Outlets", "Social Media"))
ggplot(plot_data, aes(x = information_type, y = percentage, fill = preferred_source)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "News Outlets vs. Media Preferences (2023)",x = NULL,
       y = "Percentage (%)",
       fill = "Source") +
  theme_minimal()
pew_news_project <- list(
  likes       = raw_likes,    
  dislikes    = clean_dislikes,
  preferences = clean_preferences)

