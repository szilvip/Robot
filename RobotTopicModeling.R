#Parallel analysis based on Vicky's mental health data on my Robot data


library(tidyverse) #make sure your working directory is set
library(tidytext)
library(ggplot2)
library(dplyr)
library(topicmodels)
library(janitor)

robot <- read_csv("data/robotdata.csv") %>%
  clean_names() %>%
  rename(id=text_no)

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

#ANOVA: do groups differ in answer texts
length_aov <- aov(
  word_count ~ trust_co_pilotcodes,
  data = data
)

summary(length_aov)

#TF-IDF：which words are distinctive of these posts
tokens <- data %>%
  unnest_tokens(word, answer_text) %>%
  anti_join(stop_words)

tfidf <- tokens %>%
  count(trust_co_pilotcodes, word) %>%
  bind_tf_idf(word, trust_co_pilotcodes, n)

tfidf %>%
  group_by(trust_co_pilotcodes) %>%
  slice_max(tf_idf, n = 15, with_ties = FALSE) %>%
  arrange(trust_co_pilotcodes, desc(tf_idf)) %>%
  print(n=100)




#Q2： How do emotional profiles differ across yes, no, yes/no etc items?
##AFINN
afinn <- get_sentiments("afinn")

sentiment_scores <- tokens %>%
  inner_join(afinn,
             by = "word") %>%
  group_by(id, trust_co_pilotcodes) %>%
  summarise(
    sentiment = mean(value),
    .groups = "drop"
  )


sentiment_aov <- aov(
  sentiment ~ trust_co_pilotcodes,
  data = sentiment_scores
)

summary(sentiment_aov)

