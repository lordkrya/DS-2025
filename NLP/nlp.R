setwd("C:/Users/lord-/OneDrive/Рабочий стол/DS/NLP")
library("tm")
library("RColorBrewer")
library("wordcloud")

text <- readLines("crude.txt", encoding = "UTF-8")
# Объединяем в один/документ
text <- paste(text, collapse = " ")
# это вектор строк, где каждый элемент = одна строка файла
corpus <- Corpus(VectorSource(list(text)))
# Corpus() — главная функция. Она создаёт текстовый корпус — структуру данных tm
# которая хранит: Тексты (документы) Их метаданные
# Позволяет применять к ним функции очистки (tm_map).
corpus <- tm_map(corpus, content_transformer(tolower))    # к нижнему регистру
corpus <- tm_map(corpus, stripWhitespace)                # удалить лишние пробелы
# создаёт матрицу "термины × документы".
dtm <- TermDocumentMatrix(corpus)
m <- as.matrix(dtm)
word_freqs <- sort(rowSums(m), decreasing = TRUE)
top20 <- head(word_freqs, 20)
png("withStopword.png", width = 800, height = 800, res = 150)
wordcloud(names(top20),
          top20,
          max.words = 20,
          scale = c(3, 0.5),   # регулировка размера слов (макс, мин)
          colors = brewer.pal(8, "Dark2"),
          random.order = FALSE, # FALSE: слова рисуются по убыванию частоты
          rot.per = 0.35) # Определяет долю слов, которые будут повёрнуты
dev.off()

corpus_clean <- corpus

corpus_clean <- tm_map(corpus_clean, removePunctuation)              # удалить пунктуацию
corpus_clean <- tm_map(corpus_clean, removeNumbers)                  # удалить числа
corpus_clean <- tm_map(corpus_clean, removeWords, stopwords("english")) # удалить стоп-слова
dtm <- TermDocumentMatrix(corpus_clean)
m <- as.matrix(dtm)
word_freqs <- sort(rowSums(m), decreasing = TRUE)
top20 <- head(word_freqs, 20)
png("withoutStopword.png", width = 800, height = 800, res = 150)
wordcloud(names(top20),
          top20,
          max.words = 20,
          scale = c(3, 0.5),   # регулировка размера слов (макс, мин)
          colors = brewer.pal(8, "Dark2"),
          random.order = FALSE, # FALSE: слова рисуются по убыванию частоты
          rot.per = 0.35) # Определяет долю слов, которые будут повёрнуты
dev.off()
# DocumentTermMatrix() - Создаёт матрицу, где:
# Строки = документы (например, статьи)
# Столбцы = термины (слова)
# Ячейки = вес термина в документе

corpus_v <- VCorpus(VectorSource(as.character(corpus_clean)))

control=list(weighting = weightTf)
dtm_tfidf <- DocumentTermMatrix(corpus_v,
                                control = control)
doc_index <- 1  # индекс документа crude.txt
# dtm_tfidf — это матрица DocumentTermMatrix с TF-IDF весами
# doc_index — номер документа (например, 1 для crude.txt)insta
# Преобразует эту строку в обычный числовой вектор
tfidf_values <- as.numeric(as.matrix(dtm_tfidf[doc_index, ]))
cat("   head(tfidf_values)   \n")
head(tfidf_values)
# Чтобы столбцы сохранили названия
words <- colnames(dtm_tfidf)
# Создаём data.frame: слово — TF-IDF значение
tfidf_df <- data.frame(word = words, tfidf = tfidf_values)
# Убираем слова с TF-IDF = 0
tfidf_df <- tfidf_df[tfidf_df$tfidf > 0, ]
# Сортируем по убыванию TF-IDF
tfidf_df <- tfidf_df[order(-tfidf_df$tfidf), ]
# Берём топ-20 слов
top20_tfidf <- head(tfidf_df, 20)
png("tfidf.png", width = 800, height = 800, res = 150)
wordcloud(words = top20_tfidf$word,
          freq = top20_tfidf$tfidf,
          max.words = 20,
          scale = c(3, 0.5),
          colors = brewer.pal(8, "Dark2"),
          random.order = FALSE,
          rot.per = 0.35)
dev.off()




corpus_v <- VCorpus(VectorSource(as.character(corpus)))

control=list(weighting = weightTf)
dtm_tfidf <- DocumentTermMatrix(corpus_v,
                                control = control)
doc_index <- 1  # индекс документа crude.txt
# dtm_tfidf — это матрица DocumentTermMatrix с TF-IDF весами
# doc_index — номер документа (например, 1 для crude.txt)insta
# Преобразует эту строку в обычный числовой вектор
tfidf_values <- as.numeric(as.matrix(dtm_tfidf[doc_index, ]))
cat("   head(tfidf_values)   \n")
head(tfidf_values)
# Чтобы столбцы сохранили названия
words <- colnames(dtm_tfidf)
# Создаём data.frame: слово — TF-IDF значение
tfidf_df <- data.frame(word = words, tfidf = tfidf_values)
# Убираем слова с TF-IDF = 0
tfidf_df <- tfidf_df[tfidf_df$tfidf > 0, ]
# Сортируем по убыванию TF-IDF
tfidf_df <- tfidf_df[order(-tfidf_df$tfidf), ]
# Берём топ-20 слов
top20_tfidf <- head(tfidf_df, 20)
png("withStopWord-tfidf.png", width = 800, height = 800, res = 150)
wordcloud(words = top20_tfidf$word,
          freq = top20_tfidf$tfidf,
          max.words = 20,
          scale = c(3, 0.5),
          colors = brewer.pal(8, "Dark2"),
          random.order = FALSE,
          rot.per = 0.35)
dev.off()
