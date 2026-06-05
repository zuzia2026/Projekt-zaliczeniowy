
#' ---
#' title: "Analiza recenzji"
#' author: "Autor: Magdalena Szlak, Zuzanna Ozimkowska, Marta Zabłocka"
#' date: "`r Sys.Date()`"
#' output:
#'   html_document:
#'     df_print: paged
#'     theme: readable      # Wygląd (bootstrap, cerulean, darkly, journal, lumen, paper, readable, sandstone, simplex, spacelab, united, yeti)
#'     highlight: kate      # Kolorowanie składni (haddock, kate, espresso, breezedark)
#'     toc: true            # Spis treści
#'     toc_depth: 3
#'     toc_float:
#'       collapsed: false
#'       smooth_scroll: true
#'     code_folding: hide    # Kod domyślnie zwinięty (estetyczniej)
#'     number_sections: true # Numeruje nagłówki (lepsza nawigacja)
#'     css: "custom.css"     # Możliwość stworzenia własnego stylowania (opcjonalne)
#' ---

knitr::opts_chunk$set(
  message = FALSE,
  warning = FALSE
)


#' # Wymagane pakiety
# Wymagane pakiety ----
library(tm)
library(tidyverse)
library(tidytext)
library(textdata)
library(ggplot2)
library(ggthemes)
library(wordcloud)
library(RColorBrewer)
library(SnowballC)


#' # Dane tekstowe
# Dane tekstowe ----


# Wczytanie pliku csv
dane <- read.csv("DisneylandReviews.csv", stringsAsFactors = FALSE)
text <- dane$Review_Text 

#' # Przetwarzanie i oczyszczanie tekstu
# Przetwarzanie i oczyszczanie tekstu ----

# Usuwamy krzaczki/emotikony
text <- iconv(text, to = "UTF-8", sub = "")
# Wybieramy tylko pierwsze 2000 opinii do analizy
text <- head(text, 2000)

# Tworzenie korpusu 
docs <- VCorpus(VectorSource(text))
docs <- tm_map(docs, content_transformer(tolower))       # Małe litery
docs <- tm_map(docs, removePunctuation)                  # Usuwanie interpunkcji
docs <- tm_map(docs, removeNumbers)                      # Usuwanie cyfr
docs <- tm_map(docs, removeWords, stopwords("english"))  # Usuwanie stop words (the, and, it...)
docs <- tm_map(docs, stripWhitespace)                    # Usuwanie zbędnych spacji

# Macierz TDM
tdm <- TermDocumentMatrix(docs)
m <- as.matrix(tdm)
v <- sort(rowSums(m), decreasing=TRUE)


tokeny <- data.frame(Review = names(v), freq = v, stringsAsFactors = F)
tokeny_data <- as_tibble(tokeny)




#' # Przed analizą sentymentu
# Przed analizą sentymentu ----

# Tokenizacja tekstu przy użyciu pakietu tidytext
# library(tidytext)

# Użycie unnest_tokens()
tidy_tokeny <- tokeny_data %>%
  unnest_tokens(word, Review) # Tworzenie (word) z (Review) 

# unnest_tokens() wykonuje czyszczenie
# Usuwa interpunkcję i białe znaki, zamienia tekst na małe litery itp.
# tidy_tokeny
head(tidy_tokeny, 10)


# Najczęściej występujące słowa to: the, it, and, to...
# Musimy wykonać dodatkowe czyszczenie
# z użyciem listy stopwords

# Użycie anti_join()
# 
# Wiersz ramki danych po lewej stronie zostaje zachowany,
# jeśli wartość w dopasowanej kolumnie NIE jest 
# obecna w ramce danych po prawej stronie


# Użycie unnest_tokens() z usuwaniem stopwords
tidy_tokeny <- data.frame(text = text, stringsAsFactors = FALSE) %>%
  unnest_tokens(word, text) %>%
  anti_join(stop_words)
# Liczba słów została zmniejszona
# tidy_tokeny
head(tidy_tokeny, 10)

# Sprawdzenie najczęściej występujących słów
# które rzeczywiście odzwierciedlają treść


#' # Analiza sentymentu przy użyciu słownika NRC
# Analiza sentymentu przy użyciu słownika NRC ----


# Zliczanie sentymentu
sentiment_review_nrc <- tidy_tokeny %>%
  inner_join(get_sentiments("nrc"), relationship = "many-to-many")

sentiment_review_nrc %>%
  count(sentiment)

# Zliczanie, które słowa są najczęstsze
# dla danego sentymentu
sentiment_review_nrc %>%
  count(word, sentiment) %>%
  arrange(desc(n))


# Filtrowanie analizy sentymentu
# i pozostawienie tylko słów
# o sentymencie pozytywnym lub negatywnym

sentiment_review_nrc2 <- sentiment_review_nrc %>%
  filter(sentiment %in% c("positive", "negative"))


word_counts_nrc2 <- sentiment_review_nrc2 %>%
  count(word, sentiment) %>%
  group_by(sentiment) %>%
  top_n(10, n) %>%
  ungroup() %>%
  mutate(
    word2 = fct_reorder(word, n)
  )

# Wizualizacja sentymentu
ggplot(word_counts_nrc2, aes(x=word2, y=n, fill=sentiment)) + 
  geom_col(show.legend=FALSE) +
  facet_wrap(~sentiment, scales="free") +
  coord_flip() +
  labs(x = "Słowa", y = "Liczba") +
  theme_gdocs() + 
  ggtitle("Liczba słów wg sentymentu (NRC)")

#' # Analiza sentymentu przy użyciu słownika Afinn
# Analiza sentymentu przy użyciu słownika Afinn ----


# Zliczanie sentymentu
sentiment_review_afinn <- tidy_tokeny %>%
  inner_join(get_sentiments("afinn"))

sentiment_review_afinn %>%
  count(value)

# Zliczanie, które słowa są najczęstsze
# dla danego sentymentu
sentiment_review_afinn %>%
  count(word, value) %>%
  arrange(desc(n))


# Silnie pozytywne lub silnie negatywne słowa:
# filtrowanie analizy sentymentu
# i pozostawienie tylko słów o wartości w zakresie od -5 do 5

sentiment_review_afinn3 <- sentiment_review_afinn %>%
  filter(value %in% c("3", "-3" , "4", "-4", "5", "-5"))


word_counts_afinn3 <- sentiment_review_afinn3 %>%
  count(word, value) %>%
  group_by(value) %>%
  top_n(10, n) %>%
  ungroup() %>%
  mutate(
    word2 = fct_reorder(word, n)
  )

# Wizualizacja sentymentu
ggplot(word_counts_afinn3, aes(x=word2, y=n, fill=value)) + 
  geom_col(show.legend=FALSE) +
  facet_wrap(~value, scales="free") +
  coord_flip() +
  labs(x = "Słowa", y = "Liczba") +
  theme_gdocs() + 
  ggtitle("Liczba słów wg sentymentu (AFINN)")


#' # Asocjacje - znajdowanie współwystępujących słów
# Asocjacje - znajdowanie współwystępujących słów ----





findAssocs(tdm,"wait",0.1)
findAssocs(tdm,"expensive",0.1)
findAssocs(tdm,"waste",0.1)
findAssocs(tdm,"queue",0.1)
findAssocs(tdm,"crowded",0.1)
findAssocs(tdm,"prices",0.1)


#'# Wizualizacja asocjacji
# Wizualizacja asocjacji ----


# Wytypowane słowo i próg asocjacji
target_word <- "wait"
cor_limit <- 0.2


# Oblicz asocjacje dla tego słowa
associations <- findAssocs(tdm, target_word, corlimit = cor_limit)
assoc_vector <- associations[[target_word]]
assoc_sorted <- sort(assoc_vector, decreasing = TRUE)


# Ramka danych
assoc_df <- data.frame(
  word = factor(names(assoc_sorted), levels = names(assoc_sorted)[order(assoc_sorted)]),
  score = assoc_sorted
)

# Wykres lizakowy z natężeniem
# na podstawie wartości korelacji score:
ggplot(assoc_df, aes(x = score, y = reorder(word, score), color = score)) +
  geom_segment(aes(x = 0, xend = score, y = word, yend = word), size = 1.2) +
  geom_point(size = 4) +
  geom_text(aes(label = round(score, 2)), hjust = -0.3, size = 3.5, color = "black") +
  scale_color_gradient(low = "#a6bddb", high = "#08306b") +
  scale_x_continuous(
    limits = c(0, max(assoc_df$score) + 0.1),
    expand = expansion(mult = c(0, 0.2))
  ) +
  theme_minimal(base_size = 12) +
  labs(
    title = paste0("Asocjacje z terminem: '", target_word, "'"),
    subtitle = paste0("Próg r ≥ ", cor_limit),
    x = "Współczynnik korelacji Pearsona",
    y = "Słowo",
    color = "Natężenie\nskojarzenia"
  ) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.title.x = element_text(margin = margin(t = 10)),
    axis.title.y = element_text(margin = margin(r = 10)),
    legend.position = "right"
  )









