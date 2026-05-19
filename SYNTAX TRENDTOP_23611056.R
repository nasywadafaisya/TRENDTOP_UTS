#TRENDING TOPICS ON STATISTICS 
#NIM 23611056
library(gutenbergr)
library(dplyr)
library(stringr)
library(tidytext)
library(ggplot2)
library(tidyr)
library(widyr)
library(igraph)
library(tidygraph) 
library(ggraph)

#PART1
raw_books <- gutenberg_download(c(84, 345, 43), meta_fields = "title")
tidy_books <- raw_books %>%
  group_by(title) %>%
  mutate(
    linenumber = row_number(),
    chapter = cumsum(str_detect(text, regex("^chapter [\\divxlc]", ignore_case = TRUE)))
  ) %>%
  ungroup() %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words, by = "word") %>%
  filter(str_detect(word, "^[a-z]+$"))

#PART2
word_counts <- tidy_books %>% count(title, word, sort = TRUE)
word_counts %>%
  group_by(title) %>%
  slice_max(n, n = 10) %>%
  ungroup() %>%
  mutate(word = reorder_within(word, n, title)) %>%
  ggplot(aes(n, word, fill = title)) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  facet_wrap(~title, scales = "free_y", ncol = 3) +
  labs(x = "Frekuensi Muncul", y = NULL, 
       title = "Top 10 Kata Paling Sering Muncul Berdasarkan Buku") +
  theme_minimal()

# PART3
sentiment_trajectory <- tidy_books %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  count(title, index = linenumber %/% 100, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>%
  mutate(sentiment_score = positive - negative)

ggplot(sentiment_trajectory, aes(index, sentiment_score, fill = title)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~title, scales = "free_x", ncol = 1) +
  labs(title = "Lintasan Sentimen Sepanjang Alur Cerita (Per 100 Baris)",
       x = "Progres Narasi (Indeks Blok)", y = "Skor Net Sentimen") +
  theme_minimal()

dominant_words <- tidy_books %>%
  inner_join(get_sentiments("bing"), by = "word") %>%
  count(title, word, sentiment, sort = TRUE)

dominant_words %>%
  group_by(title, sentiment) %>%
  slice_max(n, n = 5) %>% # Mengambil 5 kata positif & 5 kata negatif teratas per buku
  ungroup() %>%
  mutate(word = reorder_within(word, n, title)) %>%
  ggplot(aes(n, word, fill = sentiment)) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  facet_wrap(title ~ sentiment, scales = "free_y", ncol = 2) +
  labs(x = "Frekuensi Muncul", y = NULL, 
       title = "Kata Positif & Negatif Paling Dominan Lintas Buku") +
  theme_minimal()

afinn_sentiment <- tidy_books %>%
  inner_join(get_sentiments("afinn"), by = "word") %>%
  group_by(title, index = linenumber %/% 100) %>%
  summarize(sentiment_score = sum(value), .groups = "drop")

ggplot(afinn_sentiment, aes(index, sentiment_score, fill = title)) +
  geom_col(show.legend = FALSE) +
  facet_wrap(~title, scales = "free_x", ncol = 1) +
  labs(title = "Lintasan Sentimen Sepanjang Alur Cerita (Leksikon AFINN)",
       x = "Progres Narasi (Indeks Blok)", y = "Total Skor Nilai AFINN") +
  theme_minimal()

#PART4
book_words <- tidy_books %>% count(title, word, sort = TRUE)
total_words <- book_words %>% group_by(title) %>% summarize(total = sum(n))
book_words <- left_join(book_words, total_words, by = "title")
book_tfidf <- book_words %>% bind_tf_idf(word, title, n)

book_tfidf %>%
  group_by(title) %>%
  slice_max(tf_idf, n = 5) %>%
  ungroup() %>%
  mutate(word = reorder_within(word, tf_idf, title)) %>%
  ggplot(aes(tf_idf, word, fill = title)) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  facet_wrap(~title, scales = "free_y", ncol = 3) +
  labs(title = "Kata Paling Karakteristik Berdasarkan Bobot TF-IDF", 
       x = "Skor TF-IDF", y = NULL) +
  theme_minimal()

zipf_data <- book_words %>%
  group_by(title) %>%
  mutate(total_words = sum(n)) %>% 
  arrange(title, desc(n)) %>% 
  mutate(
    rank = row_number(), 
    term_frequency = n / total_words
  ) %>%
  ungroup()

ggplot(zipf_data, aes(x = rank, y = term_frequency, color = title)) +
  geom_line(size = 1.1, alpha = 0.8) +
  scale_x_log10() +
  scale_y_log10() +
  labs(title = "Plot Log-Log Hukum Zipf Lintas Buku",
       x = "Log(Rank)", y = "Log(Term Frequency)") +
  theme_minimal()

#PART5
book_bigrams <- raw_books %>% unnest_tokens(bigram, text, token = "ngrams", n = 2)
bigrams_separated <- book_bigrams %>% separate(bigram, c("word1", "word2"), sep = " ")
bigrams_filtered <- bigrams_separated %>%
  filter(!word1 %in% stop_words$word) %>%
  filter(!word2 %in% stop_words$word) %>%
  filter(str_detect(word1, "^[a-z]+$"), str_detect(word2, "^[a-z]+$"))

bigram_counts <- bigrams_filtered %>%
  unite(bigram, word1, word2, sep = " ") %>%
  count(title, bigram, sort = TRUE)

bigram_counts %>%
  group_by(title) %>%
  slice_max(n, n = 5, with_ties = FALSE) %>% # Menghindari jumlah bar berlebih jika ada frekuensi kembar
  ungroup() %>%
  mutate(bigram = reorder_within(bigram, n, title)) %>%
  ggplot(aes(x = n, y = bigram, fill = title)) +
  geom_col(show.legend = FALSE) +
  scale_y_reordered() +
  facet_wrap(~title, scales = "free_y", ncol = 1) + # Diubah ke 1 kolom agar teks bigram tidak saling tumpang tindih
  labs(title = "Top 5 Pasangan Kata (Bigram) Paling Sering Muncul", 
       x = "Frekuensi Muncul", y = NULL) +
  theme_bw() # Mengganti ke theme_bw yang lebih stabil dari bug rendering internal

#PART6
library(tidygraph)
library(ggraph)
graphics.off() 

word_correlations <- raw_books %>%
  mutate(section = row_number() %/% 10) %>% 
  filter(section > 0) %>%
  unnest_tokens(word, text) %>%
  filter(!word %in% stop_words$word) %>%
  filter(str_detect(word, "^[a-z]+$")) %>%
  group_by(word) %>% 
  filter(n() >= 30) %>% 
  ungroup() %>%
  pairwise_cor(word, section, sort = TRUE)

set.seed(42) 
word_correlations %>%
  filter(correlation > 0.20) %>%  
  head(100) %>% 
  as_tbl_graph() %>%
  ggraph(layout = "fr") +
  geom_edge_link(aes(edge_alpha = correlation), show.legend = TRUE, color = "darkred") +
  geom_node_point(color = "slateblue", size = 4) +
  geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
  labs(title = "Jaringan Semantik & Klaster Hubungan Kata Berpasangan",
       subtitle = "Berdasarkan Korelasi Koefisien Phi (r) Lintas Segmen Narasi") +
  theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.title = element_blank(),
    axis.text = element_blank(),
    axis.ticks = element_blank()
  )
