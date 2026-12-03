# Session 2 with government data

#PACKAGES
install.packages("tm")
install.packages("topicmodels")
install.packages("tidytext")
install.packages("quanteda")

library(tidyverse) 
library(tidytext)
library(ggplot2)
library(dplyr)
library(topicmodels)
library(janitor)

robotdata <- read_csv("data/robotdataclean.csv") %>%
  clean_names()

#How many posts belong to each topic category
robotdata %>%
  count(trust_co_pilotcodes) %>%
  arrange(desc(n))

#Select yes, yes/no, no/yes, no only
data <- robotdata %>% 
  filter(trust_co_pilotcodes %in% c("yes", "yes/no", "no/yes", "no"))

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

#ANOVA: do groups differ in post length
length_aov <- aov(
  word_count ~ trust_co_pilotcodes,
  data = data
)
summary(length_aov)

# Create a corpus from the robotdataclean
answer_text_source <- data %>%
  select(answer_text)

corpus <- Corpus(VectorSource(answer_text_source))


# Clean and preprocess the text (lowercase, remove punctuation, numbers, stopwords, and whitespace)
corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, stripWhitespace)

# Convert to a Document-Term Matrix (DTM)
dtm <- DocumentTermMatrix(corpus)


# Fit multiple LDA models with different topic numbers (k)
perplexity_values <- sapply(2:15, function(k) {
  model <- LDA(dtm, k = k, control = list(seed = 1234))  # dtm = Document-Term Matrix
  perplexity(model)
})

# Plot perplexity vs. number of topics
plot(2:15, perplexity_values, type = "b", pch = 19, col = "blue",
     xlab = "Number of Topics", ylab = "Perplexity",
     main = "Perplexity vs. Number of Topics")

#it suggests 3
# Set a seed for reproducibility
set.seed(1234)

# Fit the LDA model
lda_model <- LDA(dtm, k = 3)  # 3 topics

# The terms for each topic
terms(lda_model, 10)
topics(lda_model)

# Get the topic assignments for each document
document_topics <- as.matrix(lda_model@gamma)
head(document_topics)

# Create a tidy data frame of the topics (from LDA model)
topics_tidy <- tidy(lda_model, matrix = "beta")
topics_tidy

topics_terms <- topics_tidy %>% group_by(topic) %>% top_n(10, beta) %>% ungroup() %>% 
  arrange(topic, -beta)




top_terms_filtered <- topics_terms %>%
  filter(beta > 0.02) 
library(ggplot2)
library(dplyr)
# Plot with ggplot2
top_terms_filtered %>% mutate(term = reorder(term, beta)) %>% ggplot(aes(term, beta, fill = factor(topic))) + 
  geom_col(show.legend = TRUE) + facet_wrap(~topic, scales = "free", labeller = "label_both") + 
  xlab("Terms") + ylab("Topics") + coord_flip()
