#Parallel analysis based on Vicky's mental health data on my Robot data


library(tidyverse) #make sure your working directory is set
library(tidytext)
library(ggplot2)
library(dplyr)
library(topicmodels)
library(janitor)

robot <- read_csv("data/robotdata.csv") %>%
  clean_names()

#How many posts belong to each mental health category
robot %>%
  count(trust_co_pilotcodes) %>%
  arrange(desc(n))

# Trust categories
data<-robot %>% 
  filter(trust_co_pilotcodes %in% c("no mention","yes","yes/no", "neutral", "no/yes", "no"))

#Q2: How long are posts in each category?
data <- data %>%
  mutate(
    word_count = str_count(answer_text, "\\S+")
  )

data %>%
  group_by(trust_co_pilotcodes) %>%
  summarise(
    n = n(),
    mean_words = mean(word_count, na.rm = TRUE),
    sd_words = sd(word_count, na.rm = TRUE)
  )

