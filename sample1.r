packages <- c("tidyverse", "arules", "arulesViz", "DataExplorer")
installed <- rownames(installed.packages())
for (pkg in packages) {
  if (!(pkg %in% installed)) {
    install.packages(pkg, dependencies = TRUE)
  }
  library(pkg, character.only = TRUE)
}

df <- read.csv("C:/Users/Sarang/Downloads/SampleSuperstore - SampleSuperstore.csv", stringsAsFactors = FALSE)
names(df) <- make.names(names(df))
df <- na.omit(df)
df <- df %>% filter(Sales > 0, Quantity > 0)

ggplot(df, aes(Sales)) +
  geom_histogram(bins = 50, fill = "steelblue") +
  scale_x_log10() +
  labs(title = "Sales Distribution (log scale)")

df %>%
  count(Category, sort = TRUE) %>%
  ggplot(aes(x = reorder(Category, n), y = n, fill = Category)) +
  geom_col() +
  coord_flip() +
  labs(title = "Top Categories by Count")

df %>%
  group_by(Category) %>%
  summarise(TotalProfit = sum(Profit)) %>%
  ggplot(aes(x = reorder(Category, TotalProfit), y = TotalProfit, fill = Category)) +
  geom_col() +
  coord_flip() +
  labs(title = "Total Profit by Category")

basket_data <- df %>%
  group_by(City, Ship.Mode) %>%
  summarise(Items = paste(Sub.Category, collapse = ","))

write.csv(basket_data, "baskets.csv", row.names = FALSE)

trans <- read.transactions("baskets.csv", format = "basket", sep = ",", cols = 1)
summary(trans)
itemFrequencyPlot(trans, topN = 10, type = "absolute", col = "tomato", main = "Top 10 Frequent Items")

rules <- apriori(trans, parameter = list(supp = 0.001, conf = 0.2, maxlen = 5))
rules <- sort(rules, by = "lift", decreasing = TRUE)
inspect(head(rules, 10))

plot(rules, method = "graph", engine = "htmlwidget")
plot(rules, method = "grouped")