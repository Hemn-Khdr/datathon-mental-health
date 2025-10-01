# ---------------- Libraries ----------------
library(tm)
library(dplyr)
library(SnowballC)    # for stemming later
library(ggplot2)
library(igraph)
library(ggraph)
library(tidytext)
library(wordcloud)
library(tidyr)
library(stringr)
library(textdata)
library(reshape2)

# ---------------- Load Your Data ----------------
df_mh <- read.csv("C:/Users/hemnk/OneDrive - University of Toronto/HI/Data Vistualization/Datathon-2/Datathon2_drug_review_mh.csv")

# ---------------- Data Cleaning ----------------


# ---------------- Set ggplot Theme ----------------
theme_update(
  plot.background = element_rect(fill = "#FFFFFF", color = "#FFFFFF"),
  panel.background = element_rect(fill = "#FFFFFF", color = NA),
  axis.text.x = element_text(angle=45, face = "plain", color = "black", size = 10, hjust=1, vjust = 1, margin = margin(r = 0)),
  axis.text.y = element_text(face = "plain", color = "black", size = 11, hjust = 1, margin = margin(r = 5)),
  axis.line.x = element_line(color="black", size = .5),
  axis.line.y = element_line(color="black", size = .5),
  axis.ticks = element_blank(),
  axis.title.x = element_blank(),
  axis.title.y = element_blank(),
  plot.title = element_text(face = "bold", color = "black", size = 15, hjust = 0, margin = margin(b = 5, l=0)),
  plot.subtitle = element_text(face = "plain", color = "#737c7d", size = 10, hjust = 0, margin = margin(b = 20, l=10)),
  legend.text=element_text(face = "plain", color = "black", size = 12),
  legend.title = element_text(face = "bold", color = "black", size = 12)
)





#Data cleaning

# ---------------- Corpus ----------------
corpus_mh <- Corpus(VectorSource(df_mh$text))

# ---------------- Check transformations ----------------
getTransformations()

# ---------------- Define custom transformer ----------------
toSpace <- content_transformer(function(x, pattern) {
  return (gsub(pattern, " ", x))
})

# ---------------- Data Cleaning Steps ----------------


# Remove hyperlinks
corpus_mh <- tm_map(corpus_mh, toSpace, "(f|ht)tp\\S+\\s*")

# Remove Twitter handles and hashtags (not really in drug reviews, but harmless)
corpus_mh <- tm_map(corpus_mh, toSpace, "@[A-Za-z0-9]+|#[A-Za-z0-9]+")

# Remove emojis / non-ASCII
corpus_mh <- tm_map(corpus_mh, toSpace, "[^\x01-\x7F]")

# Remove punctuation – replace punctuation marks with " "
corpus_mh <- tm_map(corpus_mh, removePunctuation)


# Transform to lower case (need to wrap in content_transformer)
corpus_mh <- tm_map(corpus_mh, content_transformer(tolower))



# Eliminate digits
corpus_mh <- tm_map(corpus_mh, removeNumbers)



# Remove stopwords using the standard list in tm
corpus_mh <- tm_map(corpus_mh, removeWords, stopwords("english"))



# Strip whitespace
corpus_mh <- tm_map(corpus_mh, stripWhitespace)



# Stemming - reduces words to their root form


corpus_mh <- tm_map(corpus_mh, stemDocument)

writeLines(as.character(corpus_mh[[100]]))




# ---------------- Document-Term Matrix ----------------
dtm <- DocumentTermMatrix(corpus_mh)

# View summary of the DTM
dtm



# Inspect 2 documents (rows 1–2) and terms 900–910
inspect(dtm[1:2, 900:910])





# ---------------- Word Frequencies ----------------

# Convert the DTM into a standard matrix
m <- as.matrix(dtm)

# Get word frequencies (sum of columns)
freq <- colSums(m)

# Quick check: show top 20 most frequent words
head(sort(freq, decreasing = TRUE), 20)



# Order terms by frequency (highest first)
dec_ord <- order(freq, decreasing = TRUE)

# Inspect most frequently occurring terms
freq[head(dec_ord)]



# Inspect least frequently occurring terms
freq[tail(dec_ord)]


# Export frequency data to a CSV file
write.csv(freq[dec_ord], "df_mh_freq.csv")

write.csv(df_mh, "C:/Users/hemnk/OneDrive - University of Toronto/HI/Data Vistualization/Datathon-2/Datathon2_drug_review_mh_cleaned.csv", row.names = FALSE)


# Replace specific terms with consistent wording
corpus_mh <- tm_map(corpus_mh, content_transformer(gsub), 
                    pattern = "coronavirus", replacement = "covid")

corpus_mh <- tm_map(corpus_mh, content_transformer(gsub), 
                    pattern = "pfizerbion", replacement = "pfizer")

corpus_mh <- tm_map(corpus_mh, content_transformer(gsub), 
                    pattern = "pfizerbi", replacement = "pfizer")



# Define custom stopwords (domain-specific)
DrugStopwords <- c("can", "get", "now", "ive", "use", "one", "also", "will", 
                   "put", "yes", "abl", "per", "say", "take")

# Remove them
corpus_mh <- tm_map(corpus_mh, removeWords, DrugStopwords)



#

# Recreate the Document-Term Matrix with restrictions
dtmr <- DocumentTermMatrix(corpus_mh, 
                           control = list(
                             wordLengths = c(3, 20),          # keep words 3–20 characters long
                             bounds = list(global = c(3, 300)) # keep words that appear in at least 3 docs but no more than 300
                           ))

# Inspect the new DTM
dtmr




# ---------------- Word Frequencies on Modified DTM ----------------

# Compute frequency of terms in the reduced DTM
freqr <- colSums(as.matrix(dtmr))

# Create sort order
ordr <- order(freqr, decreasing = TRUE)

# Inspect most frequently occurring terms
freqr[head(ordr)]

# Inspect least frequently occurring terms
freqr[tail(ordr)]


# Find terms that occur at least 80 times
findFreqTerms(dtmr, lowfreq = 80)

# ---------------- Prepare data frame ----------------
data_frame <- data.frame(term = names(freqr), 
                         occurrences = freqr)

# ---------------- Frequency Bar Chart ----------------
p <- ggplot(subset(data_frame, occurrences > 170), aes(term, occurrences)) +
  geom_bar(stat = "identity", fill = "#801255") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p







# ---------------- Wordcloud ----------------

# Set seed so the layout is reproducible
set.seed(42)

# Create wordcloud (words with at least 100 occurrences)
wordcloud(names(freqr), 
          freqr, 
          min.freq = 100, 
          colors = brewer.pal(9, "PuRd"))


# ---------------- Term Associations ----------------

# Find terms that appear in association with "pain"
findAssocs(dtmr, "depress", 0.1)



# Find terms that appear in association with "anxiety"
findAssocs(dtmr, "anxieti", 0.15)


# Find terms that appear in association with "feel"
findAssocs(dtmr, "feel", 0.2)


#Unsupervised Information Extraction



# ---------------- Bigram Tokenizer Function ----------------
# ---------------- Text Column Cleaning ----------------

# Ensure text is stored as plain character
df_mh$text <- lapply(df_mh$text, as.character)   # in case it's a list
df_mh$text <- as.character(unlist(df_mh$text))   # unlist to character
df_mh$text <- iconv(df_mh$text, "UTF-8", "ASCII", sub = "")  # remove special characters

# Apply stemming directly to text column
df_mh$text <- stemDocument(df_mh$text)

# Check the format
class(df_mh$text)



# ---------------- Clean text column again ----------------
df_mh$text <- tolower(df_mh$text) %>%
  gsub(pattern = "(f|ht)tp\\S+\\s*", replace = " ", .) %>%   # remove links
  gsub(pattern = "@[A-Za-z0-9]+|#[A-Za-z0-9]+", replace = " ", .) %>%  # remove handles/hashtags
  gsub(pattern = "[^\x01-\x7F]", replace = " ", .)   # remove non-ASCII

# ---------------- Bigram Tokenization ----------------
bigrams <- df_mh %>%
  tidytext::unnest_tokens(bigram, text, token = "ngrams", n = 2)

# Count most frequent bigrams
bigrams %>%
  count(bigram, sort = TRUE)

#####


# ---------------- Separate bigrams ----------------
bigrams_separated <- bigrams %>%
  separate(bigram, c("word1", "word2"), sep = " ")

# ---------------- Context words to remove ----------------
context_w1 <- c("the", "my", "to")   # remove these if they appear as first word
context_w2 <- c("19", "in")          # remove these if they appear as second word

# ---------------- Load stop words ----------------
data(stop_words)

# ---------------- Filter bigrams ----------------
bigrams_filtered <- bigrams_separated %>%
  filter(!word1 %in% stop_words$word) %>%    # remove stopwords from word1
  filter(!word2 %in% stop_words$word) %>%    # remove stopwords from word2
  filter(!str_detect(word1, "^[0-9]*$")) %>% # remove numbers from word1
  filter(!str_detect(word2, "^[0-9]*$")) %>% # remove numbers from word2
  filter(!word1 %in% context_w1) %>%         # remove custom context words
  filter(!word2 %in% context_w2)             # remove custom context words




# ------------------ Generating Bi-grams ----------------
bigram_counts <- bigrams_filtered %>% 
  count(word1, word2, sort = TRUE)

# ------------------ Generating Graph -------------------
set.seed(2017)

bigram_counts %>%
  filter(n > 25) %>%              # keep only pairs occurring more than 25 times
  graph_from_data_frame() %>%
  ggraph(layout = "fr") +
  geom_edge_link(aes(edge_alpha = 0.5, edge_width = n), edge_color = "#64486b") +
  geom_node_point(color = "#940d4e", size = 2, alpha = 0.65) +
  geom_node_text(aes(label = name), vjust = 1, hjust = 1) +
  theme_void()



# Save the last generated graph to a PNG file
ggsave("Graph.png", width = 6, height = 6)




# ---------------- Directed Bigram Graph ----------------
set.seed(2017)

a <- grid::arrow(type = "closed", length = unit(.15, "inches"))

bigram_counts %>%
  filter(n > 25) %>%   # adjust threshold if needed (e.g., n > 5 for smaller dataset)
  graph_from_data_frame() %>%
  ggraph(layout = "fr") +
  geom_edge_link(aes(edge_alpha = n * 2), 
                 show.legend = FALSE,
                 arrow = a, 
                 end_cap = circle(.07, 'inches')) +
  geom_node_point(color = "#940d4e", size = 3) +
  geom_node_text(aes(label = name), vjust = 1, hjust = 1) +
  theme_void()


ggsave("Graph-Directed.png", width = 10, height =6)



# ---------------- Sentiment Analysis ----------------



# Load the AFINN sentiment lexicon
afinn <- get_sentiments("afinn")


# Load the Bing sentiment lexicon
bing <- get_sentiments("bing")



# Load the NRC sentiment lexicon
nrc <- get_sentiments("nrc")



# ---------------- Tokenize and Stem ----------------
tidy <- df_mh %>%
  tidytext::unnest_tokens(word, text) %>%         # break text into individual words
  mutate(word_stem = wordStem(word, language = "english"))  # stem each word




# ---------------- Bing Sentiment Word Counts ----------------
bing_word_counts <- tidy %>%
  inner_join(get_sentiments("bing")) %>%   # join with Bing lexicon
  count(word, sentiment, sort = TRUE)      # count positive/negative words

bing_word_counts






# ---------------- Sentiment Bar Plot ----------------
bing_word_counts %>%
  group_by(sentiment) %>%
  top_n(10) %>%                      # top 10 words per sentiment
  ungroup() %>%
  mutate(word = reorder(word, n)) %>%
  ggplot(aes(word, n, fill = sentiment)) +
  scale_fill_manual(values = c("#b01371", "#7591bf")) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~sentiment, scales = "free_y") +
  labs(y = "Contribution to sentiment",
       x = NULL) +
  coord_flip()






# ---------------- Sentiment Wordcloud ----------------
tidy %>%
  inner_join(get_sentiments("bing")) %>%   # match words with Bing sentiment
  count(word, sentiment, sort = TRUE) %>%  # count word frequency by sentiment
  acast(word ~ sentiment, value.var = "n", fill = 0) %>%  # reshape
  comparison.cloud(colors = c("#b01371", "#7591bf"),      # pink/blue palette
                   max.words = 100)                      # limit to top 100 words




# ---------------- Negation Bigrams ----------------
bigrams_separated %>%
  filter(word1 == "not") %>%   # look at bigrams starting with "not"
  count(word1, word2, sort = TRUE)





AFINN <- get_sentiments("afinn")

# ---------------- Negation Handling with AFINN ----------------
not_words <- bigrams_separated %>%
  filter(word1 == "not") %>%   # keep bigrams starting with "not"
  inner_join(AFINN, by = c(word2 = "word")) %>%  # join on second word with AFINN lexicon
  count(word2, value, sort = TRUE)

not_words




# ---------------- Visualize Negated Words ----------------
not_words %>%
  mutate(contribution = n * value) %>%                  # weight by sentiment * frequency
  arrange(desc(abs(contribution))) %>%                  # sort by strongest contributions
  head(20) %>%                                          # take top 20
  mutate(word2 = reorder(word2, contribution)) %>%      # reorder for plotting
  ggplot(aes(word2, n * value, fill = n * value > 0)) +
  scale_fill_manual(values = c("#b01371", "#7591bf")) + # colors: negative vs positive
  geom_col(show.legend = FALSE) +
  xlab("Words preceded by \"not\"") +
  ylab("Sentiment value * number of occurrences") +
  coord_flip()



# ---------------- Expanded Negation Handling ----------------
negation_words <- c("not", "no", "never", "without")

negated_words <- bigrams_separated %>%
  filter(word1 %in% negation_words) %>%              # keep bigrams where first word is a negation
  inner_join(AFINN, by = c(word2 = "word")) %>%     # match second word with AFINN sentiment
  count(word1, word2, value, sort = TRUE)

negated_words





