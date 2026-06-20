install.packages("recommenderlab")
install.packages("ggplot2")
install.packages("data.table")
install.packages("reshape2")
install.packages("dplyr")

library(recommenderlab)
library(ggplot2)
library(data.table)
library(reshape2)
library(dplyr)

books <- read.csv("C:/Users/Sarang/Downloads/archive (2)/Books.csv", sep = ",", stringsAsFactors = FALSE, encoding = "latin1")
ratings <- read.csv("C:/Users/Sarang/Downloads/archive (2)/Ratings.csv", sep = ",", stringsAsFactors = FALSE)

filtered_ratings <- ratings %>%
  filter(Book.Rating > 0)

ggplot(filtered_ratings, aes(x = Book.Rating)) +
  ggtitle("Rating Distribution") +
  xlab("Rating") +
  ylab("Count")

top_rated_books <- filtered_ratings %>%
  group_by(ISBN) %>%
  summarize(avg_rating = mean(Book.Rating), count = n()) %>%
  filter(count > 30) %>%
  arrange(desc(avg_rating)) %>%
  top_n(10, wt = avg_rating)
top_rated_books <- merge(top_rated_books, books, by = "ISBN")
ggplot(top_rated_books, aes(x = reorder(Book.Title, avg_rating), y = avg_rating)) +
  geom_bar(stat = "identity", fill = "lightgreen", color = "black") +
  coord_flip() +
  ggtitle("Top 10 Rated Books") +
  xlab("Book Title") +
  ylab("Average Rating")


# Only keep users who rated at least 20 books
active_users <- filtered_ratings %>%
  group_by(User.ID) %>%
  tally() %>%
  filter(n >= 20)

# Only keep books with at least 50 ratings
popular_books <- filtered_ratings %>%
  group_by(ISBN) %>%
  tally() %>%
  filter(n >= 50)

# Filter for just these
filtered_ratings_small <- filtered_ratings %>%
  filter(User.ID %in% active_users$User.ID, ISBN %in% popular_books$ISBN)



ratingMatrix <- dcast(filtered_ratings_small, User.ID ~ ISBN, value.var = "Book.Rating", na.rm = FALSE)
ratingMatrix <- as.matrix(ratingMatrix[,-1])
ratingMatrix <- as(ratingMatrix, "realRatingMatrix")
ratingMatrix

recommen_model <- Recommender(data = ratingMatrix, method = "IBCF", parameter = list(k = 30))
model_info <- getModel(recommen_model)
image(model_info$sim[1:20, 1:20], main = "Heatmap of the first rows and columns")

recommen_model <- Recommender(data = ratingMatrix, method = "IBCF", parameter = list(k = 30))
model_info <- getModel(recommen_model)
class(model_info$sim)
dim(model_info$sim)
top_items <- 20
image(model_info$sim[1:top_items, 1:top_items], main = "Heatmap of similarities")

set.seed(123)
sampled_data <- sample(x = c(TRUE, FALSE), size = nrow(ratingMatrix), replace = TRUE, prob = c(0.8, 0.2))
training_data <- ratingMatrix[sampled_data, ]
testing_data <- ratingMatrix[!sampled_data, ]
top_recommendations <- 10
predicted_recommendations <- predict(object = recommen_model, newdata = testing_data, n = top_recommendations)
user1_recommendations <- predicted_recommendations@items[[1]]
user1_books <- predicted_recommendations@itemLabels[user1_recommendations]
user1_book_titles <- sapply(user1_books, function(x) as.character(subset(books, ISBN == x)$Book.Title))
user1_book_titles

scheme <- evaluationScheme(ratingMatrix, method = "split", train = 0.8, given = 10, goodRating = 6)
model <- Recommender(getData(scheme, "train"), method = "IBCF", parameter = list(k = 30))
pred <- predict(model, getData(scheme, "known"), type = "ratings")
error <- calcPredictionAccuracy(pred, getData(scheme, "unknown"))
error