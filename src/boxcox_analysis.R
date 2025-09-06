#!/usr/bin/env Rscript

# load the necessary packages
source("src/packages.R")

library(MASS)

# clear all variables
rm(list = ls())

set.seed(123)
theme_set(theme_light())
options(digits = 8)
options(dplyr.summarise.inform = TRUE)




### Run experiment 1 with only one reading measure as predictor 
### use non-log-transformed reading measures
### apply the boxcox function 

# prepare experiments

# covariates (the linguistic predictors) are log-transformed
LOG_TF <- TRUE
# continuous response variables
CONT_RESP_VARIABLES <- c("FFD", "SFD", "FD", "FPRT", "FRT", "TFT", "RRT", "word_rt", "RPD_inc")

# read in data 
data <- read.csv("data/reading_measures_corrected.csv", header = TRUE, sep = "\t")
# subsitute . by _ in colnames
colnames(data) <- gsub("\\.", "_", colnames(data))

# create factors out of columns task, decoding_strategy, model
for (col in c("task", "decoding_strategy", "model")) {
  data[[col]] <- as.factor(data[[col]])
}

# find all columns with 'surprisal' and store them in variable predictors to normalize
PREDICTORS_TO_NORMALIZE <- grep("surprisal", names(data), value = TRUE)

# Helper functions
# Function to z-score normalize a vector
z_score <- function(x) {
  return((x - mean(x)) / sd(x))
}

# Function to remove outliers based on z-score
remove_outlier <- function(df, reading_measure) {
  reading_times <- as.numeric(df[[reading_measure]])
  z_score <- z_score(reading_times)
  abs_z_score <- abs(z_score)
  df$outlier <- abs_z_score > 3
  # print number of outliers / total number of reading times
  print(paste("Removed", sum(df$outlier), "outliers out of", length(df$outlier), "observations for", reading_measure))
  # remove outliers
  df <- df[df$outlier == FALSE, ]
  return(df)
}

is_significant <- function(p_value, alpha = 0.05) {
    ifelse(p_value < alpha, "significant", "not significant")
}

# Function to preprocess data for modeling
preprocess <- function(df, predictors_to_normalize) {
  # first, copy df in order to not overwrite original
  df_copy <- df
  
  # Ensure subject ID is a factor
  df_copy$subj_id <- as.factor(df_copy$subject_id)
  
  # Convert lexical frequency to log scale and normalize
  df_copy$log_lex_freq <- as.numeric(df_copy$zipf_freq)
  df_copy$log_lex_freq <- scale(df_copy$log_lex_freq)
  
  # Normalize word length
  df_copy$word_length <- scale(df_copy$word_length_with_punct)
  
  # Normalize surprisal predictors
  for (predictor in predictors_to_normalize) {
    df_copy[[predictor]] <- as.numeric(df_copy[[predictor]])
    df_copy[[predictor]] <- scale(df_copy[[predictor]])
  }
  
  return(df_copy)
}

# function to sum-contrast code factors 
named.contr.sum<-function(x, ...) {
    if (is.factor(x)) {
        x <- levels(x)
    } else if (is.numeric(x) & length(x)==1L) {
        stop("cannot create names with integer value. Pass factor levels")
    }
    x<-contr.sum(x, ...)
    colnames(x) <- paste0(rownames(x)[1:(nrow(x)-1)],'_vs_grandmean')
    return(x)
}


# re-name column task to text_type
data <- rename(data, text_type = task)
# re-order the levels of text_type (the last one is omitted in sum contrasts; use words_given as last level)
#data$text_type <- factor(data$text_type, levels = c("words_given", "article_synopsis", "summarization", "non-fiction", "fiction", "poetry"))
data$text_type <- factor(data$text_type, levels = c("article_synopsis", "summarization", "non-fiction", "fiction", "poetry", "words_given"))
# re-order the levels of decoding strategy 
#data$decoding_strategy <- factor(data$decoding_strategy, levels = c("greedy_search", "beam_search", "sampling", "topk", "topp"))
data$decoding_strategy <- factor(data$decoding_strategy, levels = c("beam_search", "sampling", "topk", "topp", "greedy_search"))

reading_measures <- c("Fix", "FPReg", "FPRT", "TFT", "RRT", "RPD_inc")
surp_predictor <- "surprisal_gpt2"

data_e1 <- data 
contrasts(data_e1$text_type) <- named.contr.sum(data_e1$text_type)
data_e1 <- preprocess(data_e1, PREDICTORS_TO_NORMALIZE)

# only focus on TFT

# remove zeros from the data 
data_e1_tft <- data_e1[data_e1$TFT != 0, ]

# no log-transformation 

# the formula 
#form_e1_tft <- "TFT ~ 1 + word_length + log_lex_freq + text_type"
form_e1_tft <- "TFT ~ 1 + text_type"

# the model 
reg_model_e1_tft <- lm(as.formula(form_e1_tft), data = data_e1_tft)

# apply the boxcox function to find the best lambda
pdf("emnlp/rebuttal/boxcox_e1_tft.pdf", width = 8, height = 6)
boxcox_result_e1_tft <- boxcox(reg_model_e1_tft, lambda = seq(-2, 2, 0.1), plotit = TRUE)
dev.off()


library(MASS)

# Fit model
reg_model_e1_tft <- lm(as.formula(form_e1_tft), data = data_e1_tft)

# Get Box-Cox results without plotting
boxcox_result <- boxcox(reg_model_e1_tft, lambda = seq(-2, 2, 0.1), plotit = FALSE)

# Extract lambda and log-likelihood
lambda_vals <- boxcox_result$x
loglik_vals <- boxcox_result$y

# Plot manually without CI
pdf("emnlp/rebuttal/boxcox_e1_tft_noCI.pdf", width = 8, height = 6)
plot(lambda_vals, loglik_vals, type = "l", lwd = 2,
     xlab = expression(lambda), ylab = "log-Likelihood")
abline(v = lambda_vals[which.max(loglik_vals)], lty = 2)  # mark optimal lambda
dev.off()


# Plot manually without CI
png("emnlp/rebuttal/boxcox_e1_tft_noCI.pdf", width = 8, height = 6)
plot(lambda_vals, loglik_vals, type = "l", lwd = 2,
     xlab = expression(lambda), ylab = "log-Likelihood")
abline(v = lambda_vals[which.max(loglik_vals)], lty = 2)  # mark optimal lambda
dev.off()
