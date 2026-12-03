#Parallel analysis based on Vicky Yiran Zhao's mental health data on clean Robot data

library(tidyverse) #make sure your working directory is set
library(tidytext)
library(ggplot2)
library(dplyr)
library(topicmodels)
library(janitor)
library(broom)

robot <- read_csv("data/robotdataclean.csv") %>%
  clean_names() %>%
  rename(id=text_no)

#Q1: How many posts belong to each mental health category
robot %>%
  count(trust_co_pilotcodes) %>%
  arrange(desc(n))

#Q1: How many posts belong to each yes, no, yes/no etc. category in mycodes
robot %>%
  count(trust_mycodes) %>%
  arrange(desc(n))

# Trust categories
data<-robot %>% 
  filter(trust_co_pilotcodes %in% c("no mention","yes","yes/no", "neutral", "no/yes", "no"))

# Trust categories in mycodes
data<-robot %>% 
  filter(trust_mycodes %in% c("no mention","yes","yes/no", "neutral", "no/yes", "no"))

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

#Q2: How long are posts in each category in responses labelled with mycodes?
data <- data %>%
  mutate(
    word_count = str_count(answer_text, "\\S+")
  )

data %>%
  group_by(trust_mycodes) %>%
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

#ANOVA: do groups differ in answer texts in responses with mycodes
length_aov <- aov(
  word_count ~ trust_mycodes,
  data = data
)

summary(length_aov)

#Q3: TF-IDF：which words are distinctive of these responses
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

#Q3: TF-IDF：which words are distinctive of these responses labelled with mycodes
tokens <- data %>%
  unnest_tokens(word, answer_text) %>%
  anti_join(stop_words)

tfidf <- tokens %>%
  count(trust_mycodes, word) %>%
  bind_tf_idf(word, trust_mycodes, n)

tfidf %>%
  group_by(trust_mycodes) %>%
  slice_max(tf_idf, n = 15, with_ties = FALSE) %>%
  arrange(trust_mycodes, desc(tf_idf)) %>%
  print(n=100)


#Q4： How do emotional profiles differ across yes, no, yes/no etc items?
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

#Q4： How do emotional profiles differ across yes, no, yes/no etc items labelled with mycodes?
##AFINN (deleted mistakenly then copied this back)
afinn <- get_sentiments("afinn")

sentiment_scores <- tokens %>%
  +   inner_join(afinn,
                 +              by = "word") %>%
  +   group_by(id, trust_mycodes) %>%
  +   summarise(
    +     sentiment = mean(value),
    +     .groups = "drop"
    +   )
 

sentiment_aov <- aov(
    +   sentiment ~ trust_mycodes,
    +   data = sentiment_scores
    + )

summary(sentiment_aov)

#Q5
##we can also do bigram in case we have double negatives
bigrams <- data %>%
  unnest_tokens(
    bigram,
    answer_text,
    token = "ngrams",
    n = 2
  )

bigrams_sep <- bigrams %>%
  separate(
    bigram,
    into = c("word1","word2"),
    sep = " "
  )


negated_sentiment <- bigrams_sep %>%
  inner_join(
    afinn,
    by = c("word2" = "word")
  ) %>%
  mutate(
    value = case_when(
      word1 %in% c("not","no","never","without") ~ -value,
      TRUE ~ value
    )
  )


sentiment_scores_negated <- negated_sentiment %>%
  group_by(id) %>%
  summarise(
    sentiment = mean(value),
    .groups = "drop"
  )

sentiment_scores_negated <- data %>%
  left_join(
    sentiment_scores_negated,
    by = "id"
  )


sentiment_aov_negated <- aov(
  sentiment ~ trust_co_pilotcodes,
  data = sentiment_scores_negated
)

summary(sentiment_aov_negated)

ggplot(sentiment_scores,
       aes(trust_co_pilotcodes,
           sentiment,
           fill = trust_co_pilotcodes)) +
  geom_boxplot()

ggplot(sentiment_scores_negated,
       aes(trust_co_pilotcodes,
           sentiment,
           fill = trust_co_pilotcodes)) +
  geom_boxplot()


#Q6
#NRC emotions
nrc <- get_sentiments("nrc")

nrc_robot_data <- tokens %>%
  inner_join(nrc, by = "word")

nrc_robot_proportions <- nrc_robot_data %>%
  count(trust_co_pilotcodes, sentiment) %>%
  group_by(trust_co_pilotcodes) %>%
  mutate(
    proportion = n / sum(n)
  )

ggplot(nrc_robot_proportions,
       aes(sentiment,
           proportion,
           fill = trust_co_pilotcodes)) +
  geom_col(position = "dodge")

nrc_robot_table <- xtabs(
  n ~ trust_co_pilotcodes + sentiment,
  data = nrc_robot_data %>%
    count(trust_co_pilotcodes, sentiment)
)

chisq.test(nrc_robot_table)

#Q6
#NRC emotions in mycodes
nrc <- get_sentiments("nrc")

nrc_robot_data <- tokens %>%
  inner_join(nrc, by = "word")

nrc_robot_proportions <- nrc_robot_data %>%
  count(trust_mycodes, sentiment) %>%
  group_by(trust_mycodes) %>%
  mutate(
    proportion = n / sum(n)
  )

ggplot(nrc_robot_proportions,
       aes(sentiment,
           proportion,
           fill = trust_mycodes)) +
  geom_col(position = "dodge")

nrc_robot_table <- xtabs(
  n ~ trust_mycodes + sentiment,
  data = nrc_robot_data %>%
    count(trust_mycodes, sentiment)
)

chisq.test(nrc_robot_table)



#RQ7. What themes characterise anxiety, depression and suicidal posts?
dtm <- tokens %>%
  count(id, word) %>%
  cast_dtm(id, word, n)

#you can use perplexity analyses but it's going to take too long here. you can try in your own time
lda_model <- LDA(
  dtm,
  k = 5,
  control = list(seed = 1234)
)

#RQ7. What themes characterise yes, no, yes/no, no/yes etc posts?
dtm <- tokens %>%
  count(id, word) %>%
  cast_dtm(id, word, n)

#you can use perplexity analyses but it's going to take too long here. you can try in your own time
lda_model <- LDA(
  dtm,
  k = 5,
  control = list(seed = 1234)
)

# beta matrix (not sure what that is...)
topics <- tidy(
  lda_model,
  matrix = "beta"
)

topics %>%
  group_by(topic) %>%
  slice_max(beta,
            n = 10) %>% 
  print(n=100)



# gamma matrix (not sure what that is...)
gamma <- tidy(
  lda_model,
  matrix = "gamma"
)

doc_topics <- gamma %>%
  group_by(document) %>%
  slice_max(gamma, n = 1)

doc_topics <- doc_topics %>%
  mutate(document = as.numeric(document)) %>%
  rename(id = document)


topic_data <- data %>%
  left_join(
    doc_topics,
    by = "id"
  )

topic_table <- table(
  topic_data$trust_co_pilotcodes,
  topic_data$topic
)

topic_table <- table(
  topic_data$trust_mycodes,
  topic_data$topic
)

chisq.test(topic_table)


