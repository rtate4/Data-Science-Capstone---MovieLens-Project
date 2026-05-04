##########################################################
# Create edx and final_holdout_test sets 
##########################################################

# Note: this process could take a couple of minutes

if(!require(tidyverse)) install.packages("tidyverse", repos = "http://cran.us.r-project.org")
if(!require(caret)) install.packages("caret", repos = "http://cran.us.r-project.org")

library(tidyverse)
library(caret)

# MovieLens 10M dataset:
# https://grouplens.org/datasets/movielens/10m/
# http://files.grouplens.org/datasets/movielens/ml-10m.zip

options(timeout = 120)

dl <- "ml-10M100K.zip"
if(!file.exists(dl))
  download.file("https://files.grouplens.org/datasets/movielens/ml-10m.zip", dl)

ratings_file <- "ml-10M100K/ratings.dat"
if(!file.exists(ratings_file))
  unzip(dl, ratings_file)

movies_file <- "ml-10M100K/movies.dat"
if(!file.exists(movies_file))
  unzip(dl, movies_file)

ratings <- as.data.frame(str_split(read_lines(ratings_file), fixed("::"), simplify = TRUE),
                         stringsAsFactors = FALSE)
colnames(ratings) <- c("userId", "movieId", "rating", "timestamp")
ratings <- ratings %>%
  mutate(userId = as.integer(userId),
         movieId = as.integer(movieId),
         rating = as.numeric(rating),
         timestamp = as.integer(timestamp))

movies <- as.data.frame(str_split(read_lines(movies_file), fixed("::"), simplify = TRUE),
                        stringsAsFactors = FALSE)
colnames(movies) <- c("movieId", "title", "genres")
movies <- movies %>%
  mutate(movieId = as.integer(movieId))

movielens <- left_join(ratings, movies, by = "movieId")

# Final hold-out test set will be 10% of MovieLens data
set.seed(1, sample.kind="Rounding") # if using R 3.6 or later
# set.seed(1) # if using R 3.5 or earlier
test_index <- createDataPartition(y = movielens$rating, times = 1, p = 0.1, list = FALSE)
edx <- movielens[-test_index,]
temp <- movielens[test_index,]

# Make sure userId and movieId in final hold-out test set are also in edx set
final_holdout_test <- temp %>% 
  semi_join(edx, by = "movieId") %>%
  semi_join(edx, by = "userId")

# Add rows removed from final hold-out test set back into edx set
removed <- anti_join(temp, final_holdout_test)
edx <- rbind(edx, removed)

rm(dl, ratings, movies, test_index, temp, movielens, removed)

#save(edx, file = "rdas/edx.rda")
#save(final_holdout_test, file = "rdas/final_holdout_test.rda")

##########################################################
# Data analysis and visualization 
##########################################################

# Summarize training data set, calculate summary values and create various tables for inspecting the data

library(tidyverse)
library(stringr)
library(lubridate)
library(scales)
library(RColorBrewer)

edx <- edx |>
  mutate(Yr = str_extract(title, "(?<=\\()\\d{4}(?=\\)$)")) |>
  mutate(GenreCount = str_count(genres, "\\|") + 1) |>
  mutate(DateEntered = as_datetime(timestamp)) |>
  mutate(YearEntered = year(DateEntered)) |>
  mutate(AgeAtReview = as.numeric(YearEntered) - as.numeric(Yr)) |>
  select(userId, DateEntered, YearEntered, AgeAtReview, movieId, title, Yr, genres, GenreCount, rating)
edx$AgeAtReview[edx$AgeAtReview < 0] <- 0

reviewcount <- edx |>
  summarize(n())
reviewcount <- format(pull(reviewcount), scientific = FALSE)
usercount <- edx |>
  summarize(n_distinct(userId))
usercount <- pull(usercount)
moviecount <- edx |>
  summarize(n_distinct(movieId))
moviecount <- pull(moviecount)
genrecombocount <- edx |>
  summarize(n_distinct(genres))
avgrating <- edx |>
  summarize(mean(rating))
avgrating = pull(avgrating)
movie_info <- edx |>
  group_by(movieId, title, Yr) |>
  summarize(review_count = n(), avg_score = mean(rating), movie_bias = mean(rating - avgrating), .groups = "keep") |>
  select(movieId, title, Yr, review_count, avg_score, movie_bias)
user_info <- edx |>
  group_by(userId) |>
  summarize(review_count = n_distinct(movieId), avg_score = mean(rating))
genre_info <- edx |>
  separate_longer_delim(genres, delim = "|") |>
  group_by(genres) |>
  summarize(movie_count = n_distinct(movieId), review_count = n(), avg_score = mean(rating), genre_sd = sd(rating)) |>
  select(Genre = genres, movie_count, review_count, avg_score, genre_sd)
user_genre_preference <- edx |>
  separate_longer_delim(genres, delim = "|") |>
  group_by(userId, genres) |>
  summarize(genre_avg = mean(rating),  Review_Count = n()) |>
  inner_join(user_info, by='userId') |>
  mutate(genre_adjustment = genre_avg - avg_score) |>
  select(userId, Genre = genres, genre_adjustment) |>
  pivot_wider(names_from = Genre, values_from = genre_adjustment, values_fill = 0)
release_yr_info <- edx |>
  group_by(Yr) |>
  summarize(YearAvg = mean(rating), MovieCount = n()) |>
  select(Yr, MovieCount, YearAvg)
reviewcounts <- edx |>
  group_by(movieId) |>
  summarize(review_count = n())
release_yr_info2 <- edx |>
  left_join(reviewcounts, by='movieId') |>
  filter(review_count < 150) |>
  group_by(Yr) |>
  summarize(YearAvg = mean(rating), MovieCount = n()) |>
  select(Yr, MovieCount, YearAvg)
review_yr_info <- edx |>
  mutate(YearEntered = year(DateEntered)) |>
  group_by(YearEntered) |>
  summarize(ReviewCount = n(), YearAvg = mean(rating)) |>
  select(YearEntered, ReviewCount, YearAvg)
AgeAtReview_info <- edx |>
  group_by(AgeAtReview) |>
  summarize(Age_Avg = mean(rating), MovieCount = n()) |>
  select(AgeAtReview, MovieCount, Age_Avg)
ReviewCountInfo <- edx |>
  group_by(movieId) |>
  summarize(n_reviews = n(), mean_rating = mean(rating)) |>
  mutate(bin = (n_reviews -1) %/% 1000 * 1000) |>
  group_by(bin) |>
  summarize(avg_rating_of_bin = mean(mean_rating), movie_count = n(), total_reviews = sum(n_reviews)) |>
  mutate(bin_range = paste0(bin, " - ", bin + 999)) |>
  select(bin_range, avg_rating_of_bin, movie_count, total_reviews)
ReviewCountInfo2 <- edx |>
  group_by(movieId) |>
  summarize(n_reviews = n(), mean_rating = mean(rating)) |>
  filter(n_reviews < 1000) |>
  mutate(bin = (n_reviews -1) %/% 100 * 100) |>
  group_by(bin) |>
  summarize(avg_rating_of_bin = mean(mean_rating), movie_count = n(), total_reviews = sum(n_reviews)) |>
  mutate(bin_range = paste0(bin, " - ", bin + 99)) |>
  select(bin_range, avg_rating_of_bin, movie_count, total_reviews)

# Use this code to create a list of movies with specific characteristics
MoviesToLookAt <- movie_info |>
  filter(Yr > 1980 & Yr < 2000 & review_count > 999)

# Use this code to view average rating by year for a specified movie
AgeAtReview_info2 <- edx |>
  inner_join(MoviesToLookAt, by = 'movieId') |>
  filter(movieId == 1198) |>
  group_by(AgeAtReview, YearEntered) |>
  summarize(Age_Avg = mean(rating), ReviewCount = n()) |>
  select(AgeAtReview, YearEntered, ReviewCount, Age_Avg)

#Table 1: edx summary information

edx_summary_stats <- c("Total number of reviews", "Total number of reviewers", "Total number of movies", "Average rating") |> as_tibble() |>
  rename(Dataset_Stat = value)
edx_summary_values <- c(reviewcount, usercount, moviecount, avgrating) |> as_tibble() |>
  rename(Dataset_Value = value)
edx_summary <- bind_cols(edx_summary_stats, edx_summary_values)

#Table 2: Example movie 1 for age at review/year of review, by movie
ExampleMovie01 <- edx |>
  inner_join(MoviesToLookAt, by = 'movieId') |>
  filter(movieId == 593) |>
  group_by(AgeAtReview, YearEntered) |>
  summarize(Age_Avg = mean(rating), ReviewCount = n()) |>
  select(AgeAtReview, YearEntered, ReviewCount, Age_Avg)

#save(ExampleMovie01, file = "rdas/SilenceLambs.rda")

#Table 3: Example movie 2 for age at review/year of review, by movie
ExampleMovie02 <- edx |>
  inner_join(MoviesToLookAt, by = 'movieId') |>
  filter(movieId == 2858) |>
  group_by(AgeAtReview, YearEntered) |>
  summarize(Age_Avg = mean(rating), ReviewCount = n()) |>
  select(AgeAtReview, YearEntered, ReviewCount, Age_Avg)

#save(ExampleMovie02, file = "rdas/AmBeauty.rda")


#Figure 1: Distribution of all ratings

custom_colors <- colorRampPalette(brewer.pal(9, "Blues")[3:8])(10)

edx |>
  ggplot(aes(rating,  fill = factor(rating) )) +
  geom_bar(color = "white", show.legend = FALSE) +
  stat_count(geom = "text", aes(label = after_stat(x)), vjust = 1.5, color = "white", size = 10) +
  scale_fill_manual(values = custom_colors) +
  #scale_fill_brewer(palette = "RdYlGn") + 
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) + 
  geom_vline(aes(xintercept = avgrating), color = "black", linewidth = 1) +
  annotate("text", x = avgrating, y = Inf, label = paste("Mean rating:", round(avgrating, 2)), vjust = 2, hjust = -0.1, color = "black", fontface = "bold") +
  labs(title = "Overall distribution of movie ratings", x = "Rating", y = "Count", fill = "Rating") +
  theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5), axis.title = element_text(face = "bold"))

#figure 1b: Distributions by genre

edx |>
  rename(Genre = genres) |>
  separate_longer_delim(Genre, delim = "|") |>
  group_by(Genre) |>
  ggplot(aes(rating,  fill = factor(rating) )) +
  geom_bar(color = "white", show.legend = FALSE) +
  stat_count(geom = "text", aes(label = after_stat(x)), vjust = 1.5, color = "white", size = 5) +
  scale_fill_manual(values = custom_colors) +
  scale_y_continuous(labels = label_number(scale_cut = cut_short_scale())) + 
  geom_vline(data = genre_info, aes(xintercept = avg_score), color = "black", linewidth = 1) +
  labs(title = "Overall distribution of movie ratings", x = "Rating", y = "Count", fill = "Rating") +
  theme(plot.title = element_text(size = 16, face = "bold", hjust = 0.5), axis.title = element_text(face = "bold")) +
  facet_wrap(~Genre, ncol = 4)

#Figure 1c: Distribution of movies' average rating

movie_info |>
  ggplot(aes(x = avg_score)) +
  geom_histogram(binwidth = 0.1, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Movies' Average Ratings", x = "Rating (0.5 - 5.0)", y = "Number of Movies")

#Figure 1c: Distribution of reviewers' average ratings

user_info |>
  ggplot(aes(x = avg_score)) +
  geom_histogram(binwidth = 0.1, fill = "steelblue", color = "white") +
  labs(title = "Distribution of Reviewers' Average Ratings", x = "Rating (0.5 - 5.0)", y = "Number of Reviewers")


#Figure 2: Boxplot showing ratings by genre

edx |>
  separate_longer_delim(genres, delim = "|") |>
  ggplot(aes(genres, rating)) +
  geom_boxplot() + 
  xlab("Movie Genre") +
  ylab("User Ratings") + 
  ggtitle("Median ratings and quartiles for movies within each genre")


#Figure 3: Histogram of rating count by user

user_info |>
  ggplot(aes(review_count)) +
  geom_histogram(color = "white", binwidth = 20) +
  scale_x_continuous() + 
  coord_cartesian(xlim = c(1, 1000)) +
  xlab("Number of reviews entered") +
  ylab("Number of users") + 
  ggtitle("Number of movie reviews completed by unique individuals")

#Figure 4: Movie ratings by year released

release_yr_info |>
  ggplot(aes(x = as.numeric(Yr), y = YearAvg)) +
  geom_point() +
  geom_smooth(method = "loess", color = "blue") + 
  coord_cartesian(ylim = c(0, 5)) +
  xlab("Release Year") +
  ylab("Average Rating") + 
  ggtitle("Average Rating by Release Year")

#Figure 5: Move ratings by year reviewed

review_yr_info |>
  filter(as.numeric(YearEntered) > 1995) |>
  ggplot(aes(x = as.numeric(YearEntered), y = YearAvg)) +
  geom_point() +
  geom_smooth(method = "loess", color = "blue") + 
  coord_cartesian(ylim = c(0, 5)) +
  xlab("Review Year") +
  ylab("Average Rating") + 
  ggtitle("Average Rating by Year Reviewed")

#Figure 6: Movie ratings by age at review

AgeAtReview_info |>
  ggplot(aes(x = as.numeric(AgeAtReview), y = Age_Avg)) +
  geom_point() +
  geom_smooth(method = "loess", color = "blue") + 
  coord_cartesian(ylim = c(0, 5), xlim = c(0, 100)) +
  xlab("Movie Age When Reviewed") +
  ylab("Average Rating") + 
  ggtitle("Average Rating by Age When Reviewed")

#Figure 7: Movie ratings by number of reviews entered

movie_info |>
  ggplot(aes(x = review_count, y = avg_score)) +
  geom_point() +
  geom_smooth(method = "loess", color = "blue") + 
  coord_cartesian(ylim = c(0, 5)) +
  xlab("Number of Reviews Entered") +
  ylab("Average Rating") + 
  ggtitle("Average Rating by Review Count")

##########################################################
# Model development and testing
##########################################################

# Carve out a 20% test set and 80% training set

#load("rdas/edx_20pct.rda")

edx_20pct <- createDataPartition(y = edx$rating, times = 1, p = 0.2, list = FALSE)

train_set <- edx[-edx_20pct,]
test_set <- edx[edx_20pct,]

test_set <- test_set %>%
  semi_join(train_set, by = "movieId") %>%
  semi_join(train_set, by = "userId")

#RMSE Calculation function

RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}

# Calculations for various models
# calc01a - overall average rating
# calc01 - average rating calculated by movie group
# calc02 - adjustment for movie effect
# calc03 - adjustment for user effect (difference between user average rating and overall average rating)
# calc04 - adjustment for release year effect (difference between average rating for movies released that year and overall average rating)
# calc05 - adjustment for review year effect (difference between average rating for movies reviewed that year and overall average rating)
# calc06 - adjustment for genre preference (difference between user average rating and user average rating for that genre)
# calc07 - adjustment for movie age at time of review (difference between average rating for age of movie and overall average rating)
# calc08 - adjustment for age at review/year of review, by movie

#lambda for movie, user, and genre preference effects
m_reg <- 73
u_reg <- 17.4
g_reg <- 3.6

#calculate mean ratings for groups of movies based on # of reviews and year released, calc movie bias within the group
movieList <- train_set |>
  group_by(movieId, Yr) |>
  summarize(ReviewCount = n(), avg_rating = mean(rating), .groups = "keep") |>
  mutate(rating_group = case_when(
    ReviewCount < 100 & Yr < 1930 ~ "< 100, 1915 - 1929",
    ReviewCount < 100 & Yr > 1929 & Yr < 1961 ~ "< 100, 1930 - 1960",
    ReviewCount < 100 & Yr > 1960 & Yr < 1981 ~ "< 100, 1961 - 1980",
    ReviewCount < 100 & Yr > 1980 ~ "< 100, 1981 +",
    ReviewCount > 99 & ReviewCount < 1000 ~ "100 - 999",
    ReviewCount > 999 ~ "1000 +",
    TRUE ~ "error"))
group_averages <- movieList |>
  group_by(rating_group) |>
  summarize(groupavgrating = mean(avg_rating))
movieList <- movieList |>
  inner_join(group_averages, by="rating_group") |>
  select(everything(), groupavgrating)
movieList <- movieList |>
  mutate(movie_bias = avg_rating - groupavgrating)


calc01a <- mean(train_set$rating)

calc01 <- movieList |>
  select(movieId, Yr, rating_pred = groupavgrating)

calc02 <- movieList |>
  mutate(movie_effect = movie_bias * (ReviewCount/(ReviewCount + m_reg))) |>
  select(movieId, Yr, movie_effect)

calc03 <- train_set |>
  group_by(userId) |>
  summarize(user_effect = sum(rating - calc01a)/(n() + u_reg))

calc04 <- train_set |>
  group_by(Yr) |>
  summarize(releaseYr_effect = mean(rating - calc01a))

calc05a <- train_set |>
  group_by(userId) |>
  summarize(useravgrating = mean(rating))

calc05b <- train_set |>
  separate_longer_delim(genres, delim = "|") |>
  group_by(userId, genres) |>
  summarize(genre_avg = mean(rating),  Review_Count = n()) 

calc05 <- calc05a |>
  inner_join(calc05b, by='userId') |>
  mutate(genre_adjustment = genre_avg - useravgrating) |>
  select(userId, Genre = genres, genre_adjustment, Review_Count)


# parameters for limiting age at review effect calculations
yr_cutoff <- 1936
totalReview_cutoff <- 900
InYearReview_cutoff <- 65

calc06 <- train_set |>
  group_by(movieId, AgeAtReview) |>
  summarize(ReviewCountInYear = n(), avg_ratingInYear = mean(rating), .groups = "keep") |>
  left_join(movieList, by='movieId') |>
  select(movieId, Yr, AgeAtReview, ReviewCount, ReviewCountInYear, avg_rating, avg_ratingInYear) |>
  mutate(ageAtReviewEffect = case_when(
    Yr > yr_cutoff & ReviewCount > totalReview_cutoff & ReviewCountInYear > InYearReview_cutoff ~ (avg_ratingInYear - avg_rating),
    TRUE ~ 0.0))


# model01 - calc01

model01 <- test_set |>
  left_join(calc01, by="movieId") |>
  pull(rating_pred)
model01_RMSE <- RMSE(test_set$rating, model01)
model01_RMSE

# model02 - calc01 + calc02

model02 <- test_set |>
  left_join(calc01, by="movieId") |>
  pull(rating_pred) + 
  test_set |>
  left_join(calc02, by='movieId') |>
  pull(movie_effect)
model02_RMSE <- RMSE(test_set$rating, model02)
model02_RMSE

# model03 - calc01 + calc02 + calc03

model03 <- test_set |>
  left_join(calc01, by="movieId") |>
  pull(rating_pred) + 
  test_set |>
  left_join(calc02, by='movieId') |>
  pull(movie_effect) +
  test_set |>
  left_join(calc03, by='userId') |>
  pull(user_effect)
model03_RMSE <- RMSE(test_set$rating, model03)
model03_RMSE

# model04 - calc01 + calc02 + calc03 + calc04

model04 <- calc01 + test_set |>
  left_join(calc02, by='movieId') |>
  pull(movie_effect) +
  test_set |>
  left_join(calc03, by='userId') |>
  pull(user_effect) +
  test_set |>
  left_join(calc04, by='Yr') |>
  pull(releaseYr_effect) 
model04_RMSE <- RMSE(test_set$rating, model04)
model04_RMSE

# model05 - calc01 + calc02 + calc03 + calc05

model05 <- calc01 + test_set |>
  left_join(calc02, by='movieId') |>
  pull(movie_effect) +
  test_set |>
  left_join(calc03, by='userId') |>
  pull(user_effect)  +
  test_set |>
  left_join(calc05, by= 'YearEntered') |>
  pull(reviewYr_effect)
model05_RMSE <- RMSE(test_set$rating, model05)
model05_RMSE

# model06 - calc01 + calc02 + calc03 + calc 05 + calc06

genre_pref_adj <- test_set |>
  separate_longer_delim(genres, delim = "|") |>
  select(userId, movieId, Genre = genres, GenreCount) |>
  left_join(calc05, by=join_by('userId', 'Genre')) |>
  select(userId, movieId, Genre, GenreCount, genre_adjustment, Review_Count) |>
  mutate(genre_adjustment = replace_na(genre_adjustment,0)) |>
  mutate(Review_Count = replace_na(Review_Count,0)) |>
  mutate(adj_calc = (1/GenreCount) * genre_adjustment * Review_Count/(g_reg + Review_Count)) |>
  group_by(userId, movieId) |>
  summarize(user_pref_adj = sum(adj_calc), .groups = "keep") |>
  select(userId, movieId, user_pref_adj)

model06 <- test_set |>
  left_join(calc01, by="movieId") |>
  left_join(calc02, by='movieId') |>
  left_join(calc03, by='userId') |>
  left_join(genre_pref_adj, join_by('userId', 'movieId')) |>
  left_join(calc06, join_by('movieId', 'AgeAtReview')) |>
  mutate(ageAtReviewEffect = replace_na(ageAtReviewEffect, 0)) |>
  mutate(prediction = rating_pred + movie_effect + user_effect + user_pref_adj + ageAtReviewEffect) |>
  select(prediction)
model06$prediction[model06$prediction < 0.5] <- 0.5
model06$prediction[model06$prediction > 5.0] <- 5.0
model06_RMSE <- RMSE(test_set$rating, model06$prediction)
model06_RMSE


#tune regularization

regvals <- seq(1930, 1939, 1)
regvals2 <- seq(500, 1000, 100)
regvals3 <- seq(50, 250, 50)
regfactors <- expand.grid(reg1 = regvals, reg2 = regvals2, reg3 = regvals3)

# Use this function to tune age when reviewed parameters (cut-off year, total reviews, reviews in year)
regfactors$RMSE <- apply(regfactors, 1, function(f){
  
  calc01a <- mean(train_set$rating)
  
  #calc01 <- movieList |>
  #select(movieId, rating_pred = groupavgrating)
  
  #calc02 <- movieList |>
  #mutate(movie_effect = movie_bias * (ReviewCount/(ReviewCount + f[1]))) |>
  #select(movieId, movie_effect)
  
  #calc03 <- train_set |>
  #group_by(userId) |>
  #summarize(user_effect = sum(rating - calc01a)/(n() + f[2]))
  
  calc01 <- movieList |>
    select(movieId, Yr, rating_pred = groupavgrating)
  
  calc02 <- movieList |>
    mutate(movie_effect = movie_bias * (ReviewCount/(ReviewCount + m_reg))) |>
    select(movieId, Yr, movie_effect)
  
  calc03 <- train_set |>
    group_by(userId) |>
    summarize(user_effect = sum(rating - calc01a)/(n() + u_reg))
  
  calc05a <- train_set |>
    group_by(userId) |>
    summarize(useravgrating = mean(rating))
  
  calc05b <- train_set |>
    separate_longer_delim(genres, delim = "|") |>
    group_by(userId, genres) |>
    summarize(genre_avg = mean(rating),  Review_Count = n(), .groups = "keep")
  
  calc05 <- calc05a |>
    inner_join(calc05b, by='userId') |>
    mutate(genre_adjustment = genre_avg - useravgrating) |>
    select(userId, Genre = genres, genre_adjustment, Review_Count)
  
  yr_cutoff <- f[1]
  totalReview_cutoff <- f[2]
  InYearReview_cutoff <- f[3]
  
  calc06 <- train_set |>
    group_by(movieId, AgeAtReview) |>
    summarize(ReviewCountInYear = n(), avg_ratingInYear = mean(rating), .groups = "keep") |>
    left_join(movieList, by='movieId') |>
    select(movieId, Yr, AgeAtReview, ReviewCount, ReviewCountInYear, avg_rating, avg_ratingInYear) |>
    mutate(ageAtReviewEffect = case_when(
      Yr > yr_cutoff & ReviewCount > totalReview_cutoff & ReviewCountInYear > InYearReview_cutoff ~ (avg_ratingInYear - avg_rating),
      TRUE ~ 0.0))
  
  #genre_pref_adj <- test_set |>
  #separate_longer_delim(genres, delim = "|") |>
  #select(userId, movieId, Genre = genres, GenreCount) |>
  #left_join(calc06, by=join_by('userId', 'Genre')) |>
  #select(userId, movieId, Genre, GenreCount, genre_adjustment, Review_Count) |>
  #mutate(genre_adjustment = replace_na(genre_adjustment,0)) |>
  #mutate(Review_Count = replace_na(Review_Count,0)) |>
  #mutate(adj_calc = (1/GenreCount) * genre_adjustment * Review_Count/(f[3] + Review_Count)) |>
  #group_by(userId, movieId) |>
  #summarize(user_pref_adj = sum(adj_calc), .groups = "keep") |>
  #select(userId, movieId, user_pref_adj)
  
  genre_pref_adj <- test_set |>
    separate_longer_delim(genres, delim = "|") |>
    select(userId, movieId, Genre = genres, GenreCount) |>
    left_join(calc05, by=join_by('userId', 'Genre')) |>
    select(userId, movieId, Genre, GenreCount, genre_adjustment, Review_Count) |>
    mutate(genre_adjustment = replace_na(genre_adjustment,0)) |>
    mutate(Review_Count = replace_na(Review_Count,0)) |>
    mutate(adj_calc = (1/GenreCount) * genre_adjustment * Review_Count/(g_reg + Review_Count)) |>
    group_by(userId, movieId) |>
    summarize(user_pref_adj = sum(adj_calc), .groups = "keep") |>
    select(userId, movieId, user_pref_adj)
  
  predicted_rating <- test_set |>
    left_join(calc01, by="movieId") |>
    left_join(calc02, by='movieId') |>
    left_join(calc03, by='userId') |>
    left_join(genre_pref_adj, join_by('userId', 'movieId')) |>
    left_join(calc06, join_by('movieId', 'AgeAtReview')) |>
    mutate(ageAtReviewEffect = replace_na(ageAtReviewEffect, 0)) |>
    mutate(prediction = rating_pred + movie_effect + user_effect + user_pref_adj + ageAtReviewEffect) |>
    select(prediction)
  predicted_rating$prediction[predicted_rating$prediction < 0.5] <- 0.5
  predicted_rating$prediction[predicted_rating$prediction > 5.0] <- 5.0
  
  return(RMSE(test_set$rating, predicted_rating$prediction))
  
})

best <- regfactors[which.min(regfactors$RMSE),]
best

regvals <- seq(50, 75, 5)
regvals2 <- seq(5, 25, 5)
regvals3 <- seq(1, 5, 1)
regfactors <- expand.grid(reg1 = regvals, reg2 = regvals2, reg3 = regvals3)

# Use this function to tune lambdas for movie effect, user effect and user genre preference
regfactors$RMSE <- apply(regfactors, 1, function(f){
  
  calc01a <- mean(train_set$rating)
  
  calc01 <- movieList |>
    select(movieId, Yr, rating_pred = groupavgrating)
  
  calc02 <- movieList |>
    mutate(movie_effect = movie_bias * (ReviewCount/(ReviewCount + f[1]))) |>
    select(movieId, Yr, movie_effect)
  
  calc03 <- train_set |>
    group_by(userId) |>
    summarize(user_effect = sum(rating - calc01a)/(n() + f[2]))
  
  #calc02 <- movieList |>
  #mutate(movie_effect = movie_bias * (ReviewCount/(ReviewCount + m_reg))) |>
  #select(movieId, Yr, movie_effect)
  
  #calc03 <- train_set |>
  #group_by(userId) |>
  #summarize(user_effect = sum(rating - calc01a)/(n() + u_reg))
  
  calc05a <- train_set |>
    group_by(userId) |>
    summarize(useravgrating = mean(rating))
  
  calc05b <- train_set |>
    separate_longer_delim(genres, delim = "|") |>
    group_by(userId, genres) |>
    summarize(genre_avg = mean(rating),  Review_Count = n(), .groups = "keep")
  
  calc05 <- calc05a |>
    inner_join(calc05b, by='userId') |>
    mutate(genre_adjustment = genre_avg - useravgrating) |>
    select(userId, Genre = genres, genre_adjustment, Review_Count)
  
  yr_cutoff <- 1936
  totalReview_cutoff <- 900
  InYearReview_cutoff <- 65
  
  calc06 <- train_set |>
    group_by(movieId, AgeAtReview) |>
    summarize(ReviewCountInYear = n(), avg_ratingInYear = mean(rating), .groups = "keep") |>
    left_join(movieList, by='movieId') |>
    select(movieId, Yr, AgeAtReview, ReviewCount, ReviewCountInYear, avg_rating, avg_ratingInYear) |>
    mutate(ageAtReviewEffect = case_when(
      Yr > yr_cutoff & ReviewCount > totalReview_cutoff & ReviewCountInYear > InYearReview_cutoff ~ (avg_ratingInYear - avg_rating),
      TRUE ~ 0.0))
  
  genre_pref_adj <- test_set |>
    separate_longer_delim(genres, delim = "|") |>
    select(userId, movieId, Genre = genres, GenreCount) |>
    left_join(calc05, by=join_by('userId', 'Genre')) |>
    select(userId, movieId, Genre, GenreCount, genre_adjustment, Review_Count) |>
    mutate(genre_adjustment = replace_na(genre_adjustment,0)) |>
    mutate(Review_Count = replace_na(Review_Count,0)) |>
    mutate(adj_calc = (1/GenreCount) * genre_adjustment * Review_Count/(f[3] + Review_Count)) |>
    group_by(userId, movieId) |>
    summarize(user_pref_adj = sum(adj_calc), .groups = "keep") |>
    select(userId, movieId, user_pref_adj)
  
  #genre_pref_adj <- test_set |>
  #separate_longer_delim(genres, delim = "|") |>
  #select(userId, movieId, Genre = genres, GenreCount) |>
  #left_join(calc05, by=join_by('userId', 'Genre')) |>
  #select(userId, movieId, Genre, GenreCount, genre_adjustment, Review_Count) |>
  #mutate(genre_adjustment = replace_na(genre_adjustment,0)) |>
  #mutate(Review_Count = replace_na(Review_Count,0)) |>
  #mutate(adj_calc = (1/GenreCount) * genre_adjustment * Review_Count/(g_reg + Review_Count)) |>
  #group_by(userId, movieId) |>
  #summarize(user_pref_adj = sum(adj_calc), .groups = "keep") |>
  #select(userId, movieId, user_pref_adj)
  
  predicted_rating <- test_set |>
    left_join(calc01, by="movieId") |>
    left_join(calc02, by='movieId') |>
    left_join(calc03, by='userId') |>
    left_join(genre_pref_adj, join_by('userId', 'movieId')) |>
    left_join(calc06, join_by('movieId', 'AgeAtReview')) |>
    mutate(ageAtReviewEffect = replace_na(ageAtReviewEffect, 0)) |>
    mutate(prediction = rating_pred + movie_effect + user_effect + user_pref_adj + ageAtReviewEffect) |>
    select(prediction)
  predicted_rating$prediction[predicted_rating$prediction < 0.5] <- 0.5
  predicted_rating$prediction[predicted_rating$prediction > 5.0] <- 5.0
  
  return(RMSE(test_set$rating, predicted_rating$prediction))
  
})

best <- regfactors[which.min(regfactors$RMSE),]
best

##########################################################
# Final Model
##########################################################

# ** Clear your R session before running the final model
# ** To run the final model, load the libraries,
# ** load the edx and final_holdout_test datasets, and run the code below.
# ** Do not re-run the edx data transformation below if it already was run in the current session or it will throw an error.

#load("rdas/edx.rda")
#load("rdas/final_holdout_test.rda")

RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}

edx <- edx |>
  mutate(Yr = str_extract(title, "(?<=\\()\\d{4}(?=\\)$)")) |>
  mutate(GenreCount = str_count(genres, "\\|") + 1) |>
  mutate(DateEntered = as_datetime(timestamp)) |>
  mutate(YearEntered = year(DateEntered)) |>
  mutate(AgeAtReview = as.numeric(YearEntered) - as.numeric(Yr)) |>
  select(userId, DateEntered, YearEntered, AgeAtReview, movieId, title, Yr, genres, GenreCount, rating)
edx$AgeAtReview[edx$AgeAtReview < 0] <- 0

final_holdout_test <- final_holdout_test |>
  mutate(Yr = str_extract(title, "(?<=\\()\\d{4}(?=\\)$)")) |>
  mutate(GenreCount = str_count(genres, "\\|") + 1) |>
  mutate(DateEntered = as_datetime(timestamp)) |>
  mutate(YearEntered = year(DateEntered)) |>
  mutate(AgeAtReview = as.numeric(YearEntered) - as.numeric(Yr)) |>
  select(userId, DateEntered, YearEntered, AgeAtReview, movieId, title, Yr, genres, GenreCount, rating)
final_holdout_test$AgeAtReview[final_holdout_test$AgeAtReview < 0] <- 0

m_reg <- 73
u_reg <- 17.4
g_reg <- 3.6
yr_cutoff <- 1936
totalReview_cutoff <- 900
InYearReview_cutoff <- 65

movieList <- edx |>
  group_by(movieId, Yr) |>
  summarize(ReviewCount = n(), avg_rating = mean(rating), .groups = "keep") |>
  mutate(rating_group = case_when(
    ReviewCount < 100 & Yr < 1930 ~ "< 100, 1915 - 1929",
    ReviewCount < 100 & Yr > 1929 & Yr < 1961 ~ "< 100, 1930 - 1960",
    ReviewCount < 100 & Yr > 1960 & Yr < 1981 ~ "< 100, 1961 - 1980",
    ReviewCount < 100 & Yr > 1980 ~ "< 100, 1981 +",
    ReviewCount > 99 & ReviewCount < 1000 ~ "100 - 999",
    ReviewCount > 999 ~ "1000 +",
    TRUE ~ "error"))
group_averages <- movieList |>
  group_by(rating_group) |>
  summarize(groupavgrating = mean(avg_rating))
movieList <- movieList |>
  inner_join(group_averages, by="rating_group") |>
  select(everything(), groupavgrating)
movieList <- movieList |>
  mutate(movie_bias = avg_rating - groupavgrating)

calc01a <- mean(edx$rating)

calc01 <- movieList |>
  select(movieId, Yr, rating_pred = groupavgrating)

calc02 <- movieList |>
  mutate(movie_effect = movie_bias * (ReviewCount/(ReviewCount + m_reg))) |>
  select(movieId, Yr, movie_effect)

calc03 <- edx |>
  group_by(userId) |>
  summarize(user_effect = sum(rating - calc01a)/(n() + u_reg))

calc05a <- edx |>
  group_by(userId) |>
  summarize(useravgrating = mean(rating))

calc05b <- edx |>
  separate_longer_delim(genres, delim = "|") |>
  group_by(userId, genres) |>
  summarize(genre_avg = mean(rating),  Review_Count = n(), .groups = "keep")

calc05 <- calc05a |>
  inner_join(calc05b, by='userId') |>
  mutate(genre_adjustment = genre_avg - useravgrating) |>
  select(userId, Genre = genres, genre_adjustment, Review_Count)

calc06 <- edx |>
  group_by(movieId, AgeAtReview) |>
  summarize(ReviewCountInYear = n(), avg_ratingInYear = mean(rating), .groups = "keep") |>
  left_join(movieList, by='movieId') |>
  select(movieId, Yr, AgeAtReview, ReviewCount, ReviewCountInYear, avg_rating, avg_ratingInYear) |>
  mutate(ageAtReviewEffect = case_when(
    Yr > yr_cutoff & ReviewCount > totalReview_cutoff & ReviewCountInYear > InYearReview_cutoff ~ (avg_ratingInYear - avg_rating),
    TRUE ~ 0.0))

genre_pref_adj <- final_holdout_test |>
  separate_longer_delim(genres, delim = "|") |>
  select(userId, movieId, Genre = genres, GenreCount) |>
  left_join(calc05, by=join_by('userId', 'Genre')) |>
  select(userId, movieId, Genre, GenreCount, genre_adjustment, Review_Count) |>
  mutate(genre_adjustment = replace_na(genre_adjustment,0)) |>
  mutate(Review_Count = replace_na(Review_Count,0)) |>
  mutate(adj_calc = (1/GenreCount) * genre_adjustment * Review_Count/(g_reg + Review_Count)) |>
  group_by(userId, movieId) |>
  summarize(user_pref_adj = sum(adj_calc), .groups = "keep") |>
  select(userId, movieId, user_pref_adj)

finalmodel <- final_holdout_test |>
  left_join(calc01, by="movieId") |>
  left_join(calc02, by='movieId') |>
  left_join(calc03, by='userId') |>
  left_join(genre_pref_adj, join_by('userId', 'movieId')) |>
  left_join(calc06, join_by('movieId', 'AgeAtReview')) |>
  mutate(ageAtReviewEffect = replace_na(ageAtReviewEffect, 0)) |>
  mutate(prediction = rating_pred + movie_effect + user_effect + user_pref_adj + ageAtReviewEffect) |>
  select(prediction)
finalmodel$prediction[finalmodel$prediction < 0.5] <- 0.5
finalmodel$prediction[finalmodel$prediction > 5.0] <- 5.0

final_RMSE <- RMSE(final_holdout_test$rating, finalmodel$prediction)
final_RMSE

# When the final model is run, R returns a final RMSE of 0.8625701