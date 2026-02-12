# ==============================================================================
# PROJECT: Billboard Hot 100 - Acoustic Longevity Analysis
# DESCRIPTION: Predicting song long-term success (>1 year) using Logistic 
#              Regression and Random Forest models.
# ==============================================================================

# 1. LOAD REQUIRED LIBRARIES

# ------------------------------------------------------------------------------

library(tidyverse)
library(ggplot2)
library(scales)
library(randomForest)
library(MASS)
library(conflicted)

conflict_prefer("select", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
#got this from gemini because I have issues

# 2. DATA IMPORT
# ------------------------------------------------------------------------------
song_pop <- read.delim("~/Documents/R/musicoset_popularity 4/song_pop.csv")
songs <- read.delim2("~/Documents/R/musicoset_metadata 4/songs.csv")
acoustic_features <- read.delim("~/Documents/R/musicoset_songfeatures 8/acoustic_features.csv")
song_chart <- read.delim("~/Documents/R/musicoset_popularity 4/song_chart.csv")

# 3. DATA PREPARATION 
# ------------------------------------------------------------------------------
musicdata <- song_pop %>% 
  left_join(songs %>% select(song_id, song_name, artists), by = "song_id") %>%
  relocate(song_id, song_name, artists, .before = 1)

#I want a dataset which shows has a coloumn that shows whether the songs is a
#one year hit or a long-term hit (>1 year)
longevity <- musicdata %>%
  group_by(song_id) %>%
  summarise(years_on_chart = n_distinct(year),
            # TARGET VARIABLE: 0 = One-year hits, 1 = Long-term hit (>1 year)
            long_hits   = as.integer(years_on_chart > 1),
            .groups        = "drop") %>%
  left_join(acoustic_features, by = "song_id") %>%
  distinct(song_id, .keep_all = TRUE)
View(longevity)
#Longevity does not have song names or artist names due to summary function

#Add song names and artist names from songs metadata
longevity <- longevity %>% 
  left_join(songs %>% select(song_id, song_name, artists), by = "song_id") 

longevity <- longetivity %>% relocate(song_id, song_name, artists, .before = 1)

# 4. EXPLORATORY DATA ANALYSIS (EDA)
# ------------------------------------------------------------------------------
summary(longevity)

#NA checks
summary(is.na(longevity))
#1451 missing entries in song_name and artists
#This isn't important because song_name and artists are variable
#just for reference...so it's easier for me to make sense of it when I look

# Class Balance
longevity_table <- table(longevity$long_hits)
#View longevity table
longevity_table
#0       1 
#15691  4711 

#Percentage breakdown of 
print(prop.table(longevity_table) * 100)
#0           1 
#76.90913   23.09087 

#Class distribution on a plot
ggplot(longevity, 
       aes(x = factor(long_hits, 
                      levels = c(0, 1),
                      labels = c("One-year Hit", "Long-term Hit")),
           fill = factor(long_hits, 
                         levels = c(0, 1),
                         labels = c("One-year Hit", "Long-term Hit")))) +
  geom_bar(aes(y = (..count..)/sum(..count..)), width = 0.6) +
  geom_text(aes(y = (..count..)/sum(..count..),
                label = scales::percent((..count..)/sum(..count..), accuracy = 0.1)),
            stat = "count",
            vjust = -0.5,
            size = 4,
            fontface = "bold") +
  scale_y_continuous(
    labels = scales::percent_format(), # Added scales:: prefix for safety
    expand = expansion(mult = c(0, 0.1))) +
  scale_fill_manual(values = c("#3b5b92", "#f6b040")) +
  labs(
    title = "Class Distribution: One-Year Hits vs Long-Term Hits",
    x     = "Hit Status",
    y     = "Percentage (%) of Songs") +
  theme(
    legend.position = "none",
    plot.title   = element_text(hjust = 0.5),
    # Added ggplot2:: prefix to every margin() call
    axis.title.x = element_text(size = 12, margin = ggplot2::margin(t = 10)),
    axis.text.x  = element_text(size = 12, margin = ggplot2::margin(t = 9)),
    axis.title.y = element_text(size = 12, margin = ggplot2::margin(r = 10)),
    axis.text.y  = element_text(size = 12, margin = ggplot2::margin(r = 6)))


# Helper: consistent labels for long_hits
hit_labels <- function(x) {
  factor(x, levels = c(0, 1), labels = c("One-Year Hits", "Long-Term Hits"))}

# Histogram Distribution 

longetivity %>%
  select(danceability, energy, valence, tempo, loudness, acousticness, instrumentalness, liveness, speechiness) %>%
  pivot_longer(everything(), names_to = "feature", values_to = "value") %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30, fill = "#b3cde3", color = "#2b2b2b") +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Histogram Distributions for Acoustic Features",
    x = "Value",
    y = "Count") +
  theme(
    plot.title = element_text(hjust = 0.5))


# (5) log_speechiness  
longevity <- longevity %>%
  mutate(log_speechiness = log(speechiness + 0.00001))

# (5) log_instrumentalness
longevity <- longevity %>%
  mutate(log_instrumentalness = log(instrumentalness + 0.00001))
#Longevity with log_instrumentalness and log_speech

longevity %>%
  select(log_instrumentalness, log_speechiness) %>%
  pivot_longer(everything(), names_to = "feature", values_to = "value") %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30, fill = "#b3cde3", color = "#2b2b2b") +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Histogram Distributions for Acoustic Features",
    x = "Value",
    y = "Count") +
  theme(
    plot.title = element_text(hjust = 0.5))


# 4.3 Acoustic Density 
# (1) acousticness, danceability, energy
longevity %>%
  pivot_longer(
    cols      = c(acousticness, danceability, energy),
    names_to  = "feature",
    values_to = "Value") %>%
  ggplot(aes(
    x = Value, 
    fill = factor(long_hits,
                  levels = c(0, 1),
                  labels = c("One-Year Hits", "Long Hits")))) +
  geom_density(alpha = 0.4) +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Acoustic Density: One-Year Hits vs Long Hits",
    fill  = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5))


# (2) log_instrumentalness, liveness, loudness 
longevity %>%
  pivot_longer(
    cols      = c(log_instrumentalness, liveness, loudness),
    names_to  = "feature",
    values_to = "Value") %>%
  ggplot(aes(
    x = Value, 
    fill = factor(long_hits,
                  levels = c(0, 1),
                  labels = c("One-Year Hits", "Long Hits")))) +
  geom_density(alpha = 0.4) +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Acoustic Density: One-Year Hits vs Long Hits",
    fill  = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5))


# (3) speechiness, valence, tempo  
longevity %>%
  pivot_longer(
    cols      = c(log_speechiness, valence, tempo),
    names_to  = "feature",
    values_to = "Value") %>%
  ggplot(aes(
    x = Value, 
    fill = factor(long_hits,
                  levels = c(0, 1),
                  labels = c("One-Year Hits", "Long Hits")))) +
  geom_density(alpha = 0.4) +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Acoustic Density: One-Year Hits vs Long Hits",
    fill  = NULL, y = NULL) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5))

# (4) log_instrumentalness  
longevity <- longevity %>%
  mutate(log_instrumentalness = log(instrumentalness + 0.00001))

longevity %>%
  pivot_longer(
    cols      = c(log_instrumentalness),
    names_to  = "feature",
    values_to = "Value") %>%
  ggplot(aes(x = Value, fill = hit_labels(long_hits))) +
  geom_density(alpha = 0.4) +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Acoustic Density: Long-Term Hits vs One-Year Hits",
    x     = NULL,
    y     = NULL) +
  theme_minimal() +
  theme(
    legend.title = element_blank())



longevity %>%
  pivot_longer(
    cols      = c(log_speechiness),
    names_to  = "feature",
    values_to = "Value") %>%
  ggplot(aes(x = Value, fill = (long_hits))) +
  geom_density(alpha = 0.4) +
  facet_wrap(~feature, scales = "free") +
  labs(
    title = "Acoustic Density: Long-Term Hits vs One-Year Hits",
    x     = NULL,
    y     = NULL) +
  theme_minimal() +
  theme(
    legend.title = element_blank())


longevity <- longevity %>%
  mutate(
    log_instrumentalness = log(instrumentalness + 0.00001),
    log_speechiness      = log(speechiness + 0.00001))

# 5. PREDICTIVE MODELING: BINARY LOGISTIC REGRESSION
# ------------------------------------------------------------------------------
set.seed(123)
n <- nrow(longevity)
train_idx <- sample(seq_len(n), size = 0.8 * n)

train_data <- longevity[train_idx, ]
test_data  <- longevity[-train_idx, ]

long_hits_regression <- glm(
  long_hits ~ acousticness + danceability + energy + 
    log_instrumentalness + liveness + loudness + 
    log_speechiness + valence + tempo, 
  data   = train_data, 
  family = binomial(link = "logit"))

summary(long_hits_regression)

#prediction 
test_probs <- predict(
  long_hits_regression,
  newdata = test_data,
  type = "response")

test_preds <- ifelse(test_probs > 0.5, 1, 0)
mean(test_preds == test_data$long_hits)

#stepwise
step_model <- step(long_hits_regression, direction = "both")

test_probs_step <- predict(step_model, newdata = test_data, type = "response")
test_preds_step <- ifelse(test_probs_step > 0.5, 1, 0)
mean(test_preds_step == test_data$long_hits)


# 6. MACHINE LEARNING: RANDOM FOREST CLASSIFIER
# ------------------------------------------------------------------------------
longevity$long_hits <- as.factor(longevity$long_hits)

set.seed(123)
train_idx <- sample(seq_len(nrow(longevity)), size = 0.8 * nrow(longevity))
train_set <- longevity[train_idx, ]
test_set  <- longevity[-train_idx, ]

rf_model <- randomForest(
  long_hits ~ danceability + energy + valence + tempo + 
    loudness + acousticness + instrumentalness + liveness,
  data       = train_set, 
  ntree      = 500, 
  importance = TRUE)

varImpPlot(rf_model, main="Feature Importance: What Drives longevity?")


 
# 7. MODEL EVALUATION
# ------------------------------------------------------------------------------
rf_preds    <- predict(rf_model, test_set)
conf_matrix <- table(Predicted = rf_preds, Actual = test_set$long_hits)
print(conf_matrix)

# Get probabilities instead of hard 0/1 classes
rf_probs <- predict(rf_model, test_set, type = "prob")[,2]
 
#Lower the threshold to 0.2
rf_preds_new <- ifelse(rf_probs > 0.2, 1, 0)
conf_matrix_new <- table(Predicted = rf_preds_new, Actual = test_set$long_hits)
print(conf_matrix_new)