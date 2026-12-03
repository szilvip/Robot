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


text_data <- c(
  "The government should invest more in healthcare and education for the public good.",
  "I believe that the current tax cuts are benefiting the wealthy while hurting the middle class.",
  "Environmental policies are critical in addressing the climate crisis. We need to take urgent action now.",
  "It's time for a change in leadership. The current administration has failed to address the rising cost of living.",
  "Politicians need to focus on the issues that matter most to everyday citizens, like jobs and healthcare.",
  "The recent election results show that voters are demanding a shift towards progressive policies.",
  "The economy is growing, but the income inequality gap is widening under the current administration.",
  "Immigration reform is long overdue. We need a fair and humane system that treats all people with dignity.",
  "I don't think the government is doing enough to protect citizens' privacy in the age of digital surveillance.",
  "The president's foreign policy has been too focused on military intervention instead of diplomacy and peace talks.",
  "There is a growing need for universal basic income to address the challenges posed by automation and AI.",
  "Many believe the current government is not doing enough to combat systemic racism in the justice system.",
  "The rise of nationalism in politics is concerning and may undermine global cooperation and peace.",
  "Social programs need to be more inclusive and targeted to help the most vulnerable communities.",
  "Healthcare should be a right, not a privilege. Universal healthcare would ensure no one is left behind.",
  "Political polarization is tearing the country apart. We need to find common ground for the good of the nation.",
  "The way the government handles immigration policies needs reform to better accommodate refugees and asylum seekers.",
  "We need to address the growing problem of student debt and make higher education more affordable for everyone.",
  "Climate change is an existential threat that requires global cooperation and immediate action.",
  "The wealth gap continues to widen, and we need policies that address the issue of wealth redistribution."
)

robotdata <- read_csv("robotdataclean.csv") %>%
  clean_names()

#How many posts belong to each topic category
robotdata %>%
  count(`Trust-CoPilotcodes`) %>%
  arrange(desc(n))
#Select yes, yes/no, no/yes, no only
data<-robotdata %>% 
  filter(`Trust-CoPilotcodes` %in% c("yes", "yes/no", "no/yes", "no"))
#Q2: How long are posts in each category?
data <- data %>%
  mutate(
    word_count = str_count(`Answer Text`, "\\S+")
  )

data %>%
  group_by(`Trust-CoPilotcodes`) %>%
  summarise(
    n = n(),
    mean_words = mean(word_count, na.rm = TRUE),
    sd_words = sd(word_count, na.rm = TRUE)
  )

#ANOVA: do groups differ in post length
length_aov <- aov(
  word_count ~ `Trust-CoPilotcodes`,
  data = data
)

# Create a corpus from the robotdataclean
corpus <- Corpus(VectorSource())

summary(length_aov)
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
