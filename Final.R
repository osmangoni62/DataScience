needed <- c("readr","tidyverse","tidytext","stringr","tm","SnowballC",
            "wordcloud","RColorBrewer","topicmodels","ggwordcloud","widyr")
for (pkg in needed) {
  if(!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
library(readr)
library(tidyverse)
library(tidytext)
library(stringr)
library(tm)
library(SnowballC)
library(wordcloud)
library(RColorBrewer)
library(topicmodels)
library(ggwordcloud)
library(widyr)

project1 <- read.csv("C:/DataScience/bangladesh_world_news3.csv", stringsAsFactors = FALSE)
head(project1)
str(project1)
project1


all_news <- project1 %>%
  mutate(
    Headline = as.character(Headline),
    Content  = as.character(Content),
    Section  = as.character(Section),
    Headline = as.character(Headline)
  )

all_news <- all_news %>% filter(!is.na(Content) & str_trim(Content) != "")

head(all_news)


str(all_news)


sapply(all_news[, c("Headline", "Summary", "Content", "Section")], function(x) sum(is.na(x)))


sapply(all_news[, c("Headline", "Summary", "Content", "Section")], function(x) sum(str_trim(x) == ""))


table(all_news$Section)


sum(duplicated(all_news))


nrow(all_news)





if (!dir.exists("plots")) dir.create("plots")


article_counts <- all_news %>%
  count(Section, name = "n") %>%
  arrange(desc(n))

p1 <- article_counts %>%
  ggplot(aes(x = reorder(Section, -n), y = n, fill = Section)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = n), vjust = -0.5, size = 3) +
  labs(title = "Number of Articles per Section",
       x = "Section", y = "Number of Articles") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

print(p1)
ggsave("plots/articles_per_section.png", plot = p1, width = 7, height = 4, dpi = 150)


# 2) Average headline length (characters)

headline_len <- all_news %>%
  mutate(headline_chars = str_length(Headline)) %>%
  group_by(Section) %>%
  summarise(avg_headline_chars = mean(headline_chars, na.rm = TRUE))

p2 <- headline_len %>%
  ggplot(aes(x = reorder(Section, -avg_headline_chars), y = avg_headline_chars, fill = Section)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(avg_headline_chars, 1)), vjust = -0.5, size = 3) +
  labs(title = "Average Headline Length by Section (chars)",
       x = "Section", y = "Avg Characters in Headline") +
  theme_minimal()

print(p2)
ggsave("plots/avg_headline_length.png", plot = p2, width = 7, height = 4, dpi = 150)


# 3) Average article length (characters)

article_len <- all_news %>%
  mutate(article_chars = str_length(Content)) %>%
  group_by(Section) %>%
  summarise(avg_article_chars = mean(article_chars, na.rm = TRUE))

p3 <- article_len %>%
  ggplot(aes(x = reorder(Section, -avg_article_chars), y = avg_article_chars, fill = Section)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(avg_article_chars)), vjust = -0.5, size = 3) +
  labs(title = "Average Article Length by Section (chars)",
       x = "Section", y = "Avg Characters in Article") +
  theme_minimal()

print(p3)
ggsave("plots/avg_article_length.png", plot = p3, width = 7, height = 4, dpi = 150)


# 4) Most common first words of headlines (raw)
first_words <- all_news %>%
  filter(!is.na(Headline) & str_trim(Headline) != "") %>%
  mutate(first_word = word(Headline, 1)) %>%
  count(first_word, sort = TRUE) %>%
  slice_head(n = 10)

p4 <- first_words %>%
  mutate(first_word = fct_reorder(first_word, n)) %>%
  ggplot(aes(x = first_word, y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 First Words in Headlines (raw)",
       x = "First Word", y = "Count") +
  theme_minimal()

print(p4)
ggsave("plots/top_first_words.png", plot = p4, width = 7, height = 4, dpi = 150)


# 5) Distribution of article lengths (histogram, chars)
p5 <- all_news %>%
  mutate(article_chars = str_length(Content)) %>%
  filter(article_chars > 0) %>%
  ggplot(aes(x = article_chars)) +
  geom_histogram(binwidth = 500, fill = "purple", color = "white") +
  labs(title = "Distribution of Article Lengths (characters)",
       x = "Characters per Article", y = "Number of Articles") +
  theme_minimal()

print(p5)
ggsave("plots/article_length_hist.png", plot = p5, width = 8, height = 4, dpi = 150)


## TOPIC MODEELING PART

# --- Packages ---
needed <- c("ggwordcloud","tidyverse", "tidytext", "tm", "SnowballC", "stringr","wordcloud", "RColorBrewer","topicmodels")
for (pkg in needed) if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
library(tidyverse)
library(tidytext)
library(tm)
library(SnowballC)
library(stringr)
library(wordcloud)
library(RColorBrewer)
library(topicmodels)
library(ggwordcloud)

# Step 1: Backup raw data
all_news_raw <- all_news   # keep original untouched

# Step 2: Preprocessing for Topic Modeling
all_news_topic <- all_news %>%
  mutate(clean_content = Content,
         doc_id = row_number()) %>%  # assign document IDs here
  # 1. Lowercase
  mutate(clean_content = tolower(clean_content)) %>%
  # 2. Remove punctuation
  mutate(clean_content = str_replace_all(clean_content, "[[:punct:]]", " ")) %>%
  # 3. Remove numbers
  mutate(clean_content = str_replace_all(clean_content, "[0-9]", " ")) %>%
  # 4. Remove extra whitespace
  mutate(clean_content = str_squish(clean_content))

# 5. Remove stopwords (default + custom)
stopwords_custom <- c(
  stopwords("en"),           # default English stopwords
  "said", "also", "news", "will", "say", "one", "two", "new", "get", "people",
  "bangladesh",              # country name (too frequent)
  "pm", "government", "minister", "police", "polici", "official", # common titles/roles
  "day", "year", "time", "work", "today"                           # repetitive words
)
all_news_topic$clean_content <- removeWords(all_news_topic$clean_content, stopwords_custom)

# 6. Tokenization
tokens <- all_news_topic %>%
  select(doc_id, clean_content) %>%   # include doc_id
  unnest_tokens(word, clean_content)

# 7. Remove very short words (<3 characters)
tokens <- tokens %>% filter(str_length(word) >= 3)

# 8. Stemming
tokens <- tokens %>% mutate(stem = wordStem(word, language = "en"))

View(tokens)

# 9. Top 20 frequent words check (sanity check, optional)
top_words <- tokens %>% count(stem, sort = TRUE) %>% slice_head(n = 20)
print(top_words)

# 1) Document-Term Matrix (DTM) - raw counts
dtm <- tokens %>%
  count(doc_id, stem) %>%               # count occurrences of each stem per document
  cast_dtm(document = doc_id, term = stem, value = n)

# Check DTM
dtm

# 2) Term Frequency (TF)
tf <- tokens %>%
  count(doc_id, stem, sort = TRUE) %>%  # raw counts
  group_by(doc_id) %>%
  mutate(tf = n / sum(n)) %>%           # normalize by document word count
  ungroup()

# 3) Inverse Document Frequency (IDF)
idf <- tokens %>%
  distinct(doc_id, stem) %>%            # unique stem per document
  count(stem, name = "doc_count") %>%   # number of documents containing each stem
  mutate(idf = log(nrow(all_news_topic) / doc_count))

# 4) TF-IDF
tfidf <- tf %>%
  left_join(idf, by = "stem") %>%
  mutate(tf_idf = tf * idf) %>%
  arrange(desc(tf_idf))

# 5) Top Words Check
top_words_tfidf <- tfidf %>%
  group_by(stem) %>%
  summarise(total_tf_idf = sum(tf_idf, na.rm = TRUE)) %>%
  arrange(desc(total_tf_idf)) %>%
  slice_head(n = 20)

print(top_words_tfidf)

# 6) Visualization & Insights

# 6.1 Word Cloud - frequency of stems
word_freq <- tokens %>%
  count(stem, sort = TRUE)

wordcloud(words = word_freq$stem, freq = word_freq$n,
          max.words = 100, random.order = FALSE,
          colors = RColorBrewer::brewer.pal(8, "Set2"))

# 6.2 Bar plot - top 20 frequent stems
top20_words <- word_freq %>% slice_head(n = 20)
top20_words
p1 <- top20_words %>%
  mutate(stem = fct_reorder(stem, n)) %>%
  ggplot(aes(x = stem, y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 20 Frequent Words (Stems)",
       x = "Word (Stem)", y = "Frequency") +
  theme_minimal()

print(p1)

# 6.3 Word Cloud - TF-IDF
tfidf_words <- tfidf %>%
  group_by(stem) %>%
  summarise(total_tf_idf = sum(tf_idf, na.rm = TRUE)) %>%
  arrange(desc(total_tf_idf))

wordcloud(words = tfidf_words$stem, freq = tfidf_words$total_tf_idf,
          max.words = 100, random.order = FALSE,
          colors = RColorBrewer::brewer.pal(8, "Dark2"))

# 6.4 Bar plot - top 20 TF-IDF stems
top20_tfidf <- tfidf_words %>% slice_head(n = 20)

p2 <- top20_tfidf %>%
  mutate(stem = fct_reorder(stem, total_tf_idf)) %>%
  ggplot(aes(x = stem, y = total_tf_idf)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(title = "Top 20 Words by TF-IDF",
       x = "Word (Stem)", y = "TF-IDF Score") +
  theme_minimal()

print(p2)


# Step 1: Decide number of topics
k <- 9  # you can change to 10, 15, etc. after experimentation

# Step 2: Fit LDA model
lda_model <- LDA(dtm, k = k, control = list(seed = 1234))

# Step 3: Extract top terms per topic
topics_terms <- tidy(lda_model, matrix = "beta")   # beta = P(term | topic)
top_terms <- topics_terms %>%
  group_by(topic) %>%
  slice_max(beta, n = 10) %>%   # top 10 terms per topic
  ungroup() %>%
  arrange(topic, -beta)

print(top_terms)

# Step 4: Visualize top terms per topic (bar plot)
top_terms %>%
  mutate(term = reorder_within(term, beta, topic)) %>%
  ggplot(aes(term, beta, fill = factor(topic))) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~ topic, scales = "free") +
  coord_flip() +
  scale_x_reordered() +
  labs(title = paste("Top Terms per Topic (k =", k, ")"),
       x = "Term", y = "Probability") +
  theme_minimal()

# Step 5: Topic distribution per document
doc_topics <- tidy(lda_model, matrix = "gamma")   # gamma = P(topic | document)
head(doc_topics)   # shows topic probabilities for each document

#assign each document to its dominant topic
doc_dominant <- doc_topics %>%
  group_by(document) %>%
  slice_max(gamma, n = 1) %>%
  ungroup()

head(doc_dominant)

top_terms %>%
  group_by(topic) %>%
  top_n(20, beta) %>%  # safer selection of top terms per topic
  ungroup() %>%
  ggplot(aes(label = term, size = beta, color = factor(topic))) +
  geom_text_wordcloud_area() +
  facet_wrap(~topic) +
  scale_size_area(max_size = 10) +
  theme_minimal() +
  labs(title = paste("Wordclouds of Top Terms per Topic (k =", k, ")"),
       color = "Topic")

top_terms %>%
  group_by(topic) %>%
  summarise(terms = paste(term, collapse = ", ")) %>%
  print(n = Inf)


# END TUHIN



# START RAHAT


## NAME ENTITY EXTRACTION--
#  Backup raw data for NER
all_news_ner <- all_news_raw   # keep original untouched

# Step 1: Minimal Cleaning for NER
library(dplyr)
library(stringr)

all_news_ner <- all_news_ner %>%
  # 1. Keep a copy of the original content for reference
  mutate(original_content = Content,
         clean_content = Content) %>%
  # 2. Remove unwanted punctuation (but keep periods if you want sentence tokenization later)
  mutate(clean_content = str_replace_all(clean_content, "[^\\w\\s\\.]", " ")) %>%
  # 3. Replace multiple spaces with a single space
  mutate(clean_content = str_squish(clean_content)) %>%
  # 4. Optional: lowercase only if your NER library requires it (spacyr works better with original case)
  mutate(clean_content = clean_content)  # keep case as is

View(all_news_ner)

if (!requireNamespace("spacyr", quietly = TRUE)) install.packages("spacyr")
library(spacyr)
spacy_install()
library(dplyr)
library(stringr)

# --- Initialize spaCy ---
# This will use the small English model; safe to run multiple times
spacy_initialize(model = "en_core_web_sm")

# --- 1. Parse documents and extract entities ---
parsed <- spacy_parse(all_news_ner$clean_content,
                      entity = TRUE,
                      nounphrase = FALSE,
                      multithread = TRUE)
View(parsed)
# --- 2. Extract only named entities ---
entities_only <- entity_extract(parsed)



# --- 3. Inspect NER output ---
head(entities_only)
View(entities_only)

# --- 4. Quick frequency table of entities ---
entity_freq <- entities_only %>%
  group_by(entity_type, entity) %>%   
  summarise(count = n(), .groups = 'drop') %>%
  arrange(desc(count))

# --- 5. View top 20 entities ---
head(entity_freq, 20)

# --- NER Visualization & Insights ---
library(ggplot2)
library(ggwordcloud)
library(dplyr)
library(RColorBrewer)

# 1) Quick frequency table of entities by type
entity_counts <- entities_only %>%
  group_by(entity_type, entity) %>%
  summarise(count = n(), .groups = 'drop') %>%
  arrange(desc(count))

# Top 20 entities overall
top_entities <- entity_counts %>% slice_head(n = 20)

# Bar plot: top 20 entities
p1 <- top_entities %>%
  ggplot(aes(x = reorder(entity, count), y = count, fill = entity_type)) +
  geom_col(show.legend = TRUE) +
  coord_flip() +
  labs(title = "Top 20 Named Entities",
       x = "Entity", y = "Frequency", fill = "Entity Type") +
  theme_minimal()

print(p1)

# 2) Bar plot: entity types (how many of each type)
entity_type_counts <- entities_only %>%
  group_by(entity_type) %>%
  summarise(count = n(), .groups = 'drop') %>%
  arrange(desc(count))

p2 <- entity_type_counts %>%
  ggplot(aes(x = reorder(entity_type, count), y = count, fill = entity_type)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  labs(title = "Named Entity Types Frequency",
       x = "Entity Type", y = "Count") +
  theme_minimal()

print(p2)

# 3) Wordcloud of entities (size = frequency)
wordcloud(words = entity_counts$entity,
          freq = entity_counts$count,
          max.words = 100,
          random.order = FALSE,
          colors = RColorBrewer::brewer.pal(8, "Set2"))

# Top 5 entities per type
top_entities_by_type <- entities_only %>%
  group_by(entity_type, entity) %>%
  summarise(count = n(), .groups = 'drop') %>%
  arrange(entity_type, desc(count)) %>%
  group_by(entity_type) %>%
  slice_head(n = 5) %>%
  ungroup()

# Bar plot
p3 <- top_entities_by_type %>%
  ggplot(aes(x = reorder(entity, count), y = count, fill = entity_type)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~entity_type, scales = "free") +
  coord_flip() +
  labs(title = "Top 5 Entities per Entity Type",
       x = "Entity", y = "Frequency") +
  theme_minimal()

print(p3)

# Install widyr if missing
if(!requireNamespace("widyr", quietly = TRUE)) install.packages("widyr")
library(widyr)

co_occurrence <- entities_only %>%
  pairwise_count(entity, doc_id, sort = TRUE)

# View top 20 co-occurring entity pairs
head(co_occurrence, 20)

# Top 10 entities overall
head(entity_counts, 10)

# Top 5 entity types by count
head(entity_type_counts, 5)


# END RAHAT
