
library(tidyverse) #make sure your working directory is set
library(tidytext)
library(ggplot2)
library(dplyr)
library(topicmodels)
mh <- read_csv("Mental health data.csv")
#RQ1:How do linguistic patterns differ across anxiety, depression, suicidal and non-distressed posts?

#How many posts belong to each mental health category
mh %>%
  count(status) %>%
  arrange(desc(n))
# Depression, suicidal and anxiety only
data<-mh %>% 
  filter(status %in% c("Depression","Suicidal","Anxiety"))
#Q2: How long are posts in each category?
data <- data %>%
  mutate(
    word_count = str_count(statement, "\\S+")
  )

data %>%
  group_by(status) %>%
  summarise(
    n = n(),
    mean_words = mean(word_count, na.rm = TRUE),
    sd_words = sd(word_count, na.rm = TRUE)
  )

#ANOVA: do groups differ in post length
length_aov <- aov(
  word_count ~ status,
  data = data
)

summary(length_aov)

#TF-IDF：which words are distinctive of these posts
tokens <- data %>%
  unnest_tokens(word, statement) %>%
  anti_join(stop_words)

tfidf <- tokens %>%
  count(status, word) %>%
  bind_tf_idf(word, status, n)

tfidf %>%
  group_by(status) %>%
  slice_max(tf_idf, n = 15)
#so many i've, i'm not recognised by stop_words because they're social media writings. we need to manually get rid of them

extra_stopwords <- tibble(
  word = c(
    "i'm","i’ve","i've","im","ive",
    "it's","its",
    "don't","dont",
    "can't","cant",
    "didn't","didnt",
    "doesn't","doesnt",
    "haven't","havent",
    "isn't","isnt",
    "that's","thats",
    "i'll","ill",
    "you're","youre",
    "we're","were",
    "i’m","i’ve","i’ll",
    "it’s",
    "don’t",
    "can’t",
    "didn’t",
    "doesn’t",
    "haven’t",
    "isn’t",
    "that’s",
    "you’re",
    "we’re",
    # contractions
    "don","didn","isn","wasn",
    "haven","hasn","hadn",
    "couldn","shouldn","wouldn",
    "won","wont",
    "gon","wan",
    
    # websites / urls
    "http","https",
    "t.co",
    "imgur.com",
    
    # encoding problems
    "iâ","ð","â",
    
    # usernames / junk terms
    "perdedorsoy",
    "theekween",
    "thelmasherbs",
    "00b",
    "it.i",
    "wallsi'm"
  )
)

tokens <- data %>%
  unnest_tokens(word, statement) %>%
  anti_join(stop_words) %>%
  anti_join(extra_stopwords) 


tfidf <- tokens %>%
  count(status, word) %>%
  bind_tf_idf(word, status, n)


tfidf %>%
  group_by(status) %>%
  slice_max(tf_idf, n = 15, with_ties = FALSE) %>%
  arrange(status, desc(tf_idf))%>%
  print(n=100)
#you can clean this further

#Q2： How do emotional profiles differ across anxiety, depression, and suicidal posts?
##AFINN
afinn <- get_sentiments("afinn")

sentiment_scores <- tokens %>%
  inner_join(afinn,
             by = "word") %>%
  group_by(ID, status) %>%
  summarise(
    sentiment = mean(value),
    .groups = "drop"
  )

sentiment_aov <- aov(
  sentiment ~ status,
  data = sentiment_scores
)

summary(sentiment_aov)

###we can also do bigram in case we have double negatives
bigrams <- data %>%
  unnest_tokens(
    bigram,
    statement,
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
  group_by(ID) %>%
  summarise(
    sentiment = mean(value),
    .groups = "drop"
  )

sentiment_scores_negated <- data %>%
  left_join(
    sentiment_scores_negated,
    by = "ID"
  )

sentiment_aov_negated <- aov(
  sentiment ~ status,
  data = sentiment_scores_negated
)

summary(sentiment_aov_negated)

ggplot(sentiment_scores,
       aes(status,
           sentiment,
           fill = status)) +
  geom_boxplot()

ggplot(sentiment_scores_negated,
       aes(status,
           sentiment,
           fill = status)) +
  geom_boxplot()
###not too much difference

##NRC emotions
nrc <- get_sentiments("nrc")

emotion_data <- tokens %>%
  inner_join(nrc, by = "word")

emotion_props <- emotion_data %>%
  count(status, sentiment) %>%
  group_by(status) %>%
  mutate(
    proportion = n / sum(n)
  )

ggplot(emotion_props,
       aes(sentiment,
           proportion,
           fill = status)) +
  geom_col(position = "dodge")

emotion_table <- xtabs(
  n ~ status + sentiment,
  data = emotion_data %>%
    count(status, sentiment)
)

chisq.test(emotion_table)

#RQ3. What themes characterise anxiety, depression and suicidal posts?
dtm <- tokens %>%
  count(ID, word) %>%
  cast_dtm(ID, word, n)

#you can use perplexity analyses but it's going to take too long here. you can try in your own time
lda_model <- LDA(
  dtm,
  k = 5,
  control = list(seed = 1234)
)

library(broom)

topics <- tidy(
  lda_model,
  matrix = "beta"
)

topics %>%
  group_by(topic) %>%
  slice_max(beta,
            n = 10) %>% 
  print(n=100)


gamma <- tidy(
  lda_model,
  matrix = "gamma"
)

doc_topics <- gamma %>%
  group_by(document) %>%
  slice_max(gamma,
            n = 1)

doc_topics <- doc_topics %>%
  mutate(
  document = as.numeric(document)
) %>%
  rename(ID = document)

topic_data <- data %>%
  left_join(
    doc_topics,
    by = "ID"
  )

topic_table <- table(
  topic_data$status,
  topic_data$topic
)

chisq.test(topic_table)

#Q4： To what extent can linguistic features predict suicidal posts?

analysis_data <- data %>%
  mutate(
    suicidal =
      ifelse(
        status == "Suicidal",
        1,
        0
      )
  )

analysis_data <- analysis_data %>%
  mutate(
    word_count =
      str_count(statement,
                "\\S+")
  )

analysis_data <- analysis_data %>%
  left_join(
    sentiment_scores %>%
      select(ID, sentiment),
    by = "ID"
  )

##model 1: sentiment only
glm1 <- glm(
  suicidal ~ sentiment,
  family = "binomial",
  data = analysis_data
)

summary(glm1)

##model 2:sentiment and length
glm2 <- glm(
  suicidal ~
    sentiment +
    word_count,
  family = "binomial",
  data = analysis_data
)

summary(glm2)

### +topic
analysis_data <- analysis_data %>%
  left_join(
    doc_topics %>%
      select(ID, topic),
    by = "ID"
  )

glm3 <- glm(
  suicidal ~
    sentiment +
    word_count +
    factor(topic),
  family = "binomial",
  data = analysis_data
)

summary(glm3)
