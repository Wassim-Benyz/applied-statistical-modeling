# Libraries
library(ggplot2)
library(dplyr)

# Load dataset
imdb <- read.csv("data/imdb_top_1000.csv", stringsAsFactors = FALSE)


# Check structure
str(imdb)

# First rows
head(imdb)

# Basic summary
summary(imdb)


# Rename columns for easier use
names(imdb) <- make.names(names(imdb))

# Clean Gross column (remove $ and commas)
imdb$Gross <- gsub("[\\$,]", "", imdb$Gross)
imdb$Gross <- as.numeric(imdb$Gross)

# Convert Runtime to numeric (strip " min")
imdb$Runtime <- gsub(" min", "", imdb$Runtime)
imdb$Runtime <- as.numeric(imdb$Runtime)

# Check for missing values
colSums(is.na(imdb))

# Summary of numerical variables
summary(select(imdb, IMDB_Rating, Meta_score, No_of_Votes))

# Most common genres
table(imdb$Genre)[1:10]

# Average rating by certificate
aggregate(IMDB_Rating ~ Certificate, data = imdb, mean)

# Histogram of ratings
ggplot(imdb, aes(x = IMDB_Rating)) +
  geom_histogram(binwidth = 0.2, fill = "steelblue", color = "white") +
  labs(title = "Distribution of IMDb Ratings")

# Scatterplot of votes vs rating
ggplot(imdb, aes(x = No_of_Votes, y = IMDB_Rating)) +
  geom_point(alpha = 0.5) +
  labs(title = "Votes vs IMDb Rating")

# Boxplot of rating by certificate
ggplot(imdb, aes(x = Certificate, y = IMDB_Rating)) +
  geom_boxplot() +
  labs(title = "Ratings by Certificate")

# Average rating by release year
imdb$Released_Year <- as.numeric(gsub("[^0-9]", "", imdb$Released_Year))
ggplot(imdb, aes(x = Released_Year, y = IMDB_Rating)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  labs(title = "Ratings over Time")


# Hypothesis 1: difference in rating by genre
# Use only main genre (first word before comma)
imdb$MainGenre <- sapply(strsplit(imdb$Genre, ","), `[`, 1)
anova_model <- aov(IMDB_Rating ~ MainGenre, data = imdb)
summary(anova_model)

# Hypothesis 2: difference in rating by certificate group
# Group certificates into Family vs Adult
family_certs <- c("G", "PG", "PG-13", "U")
imdb$CertGroup <- ifelse(imdb$Certificate %in% family_certs, "Family", "Adult")

# Check group counts
table(imdb$CertGroup)

# Compare ratings between Family vs Adult films
t.test(IMDB_Rating ~ CertGroup, data = imdb)


# Hypothesis 3: relation between release year and rating
cor.test(imdb$Released_Year, imdb$IMDB_Rating, use = "complete.obs")
lm_model <- lm(IMDB_Rating ~ Released_Year, data = imdb)
summary(lm_model)


