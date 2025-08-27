#!/usr/bin/env Rscript

# load the necessary packages
source("src/packages.R")

# clear all variables
rm(list = ls())

set.seed(123)
theme_set(theme_light())
options(digits = 8)
options(dplyr.summarise.inform = TRUE)



# create a results folder with subdirectories for e1 to e3 if they don't exist yet
if (!dir.exists("results")) {
  dir.create("results")
}

for (i in 1:3) {
  if (!dir.exists(paste0("results/e", i))) {
    dir.create(paste0("results/e", i))
  }
}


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




### Experiment 1 ###
# Which text type elicits high or low reading times?

# # v1: excluding psycholinguistic predictors 
# form_e1_1 <- paste0(reading_measure, " ~ 1 + (1|subj_id) + text_type")

# # v2: including psycholinguistic predictors 
# form_e1_2 <- paste0(reading_measure, " ~ 1 + (1|subj_id) + word_length + log_lex_freq + ", surp_predictor, " + text_type")

results_e1_1 <- data.frame()
results_e1_2 <- data.frame()

data_e1 <- data
# contrast-code text_type
contrasts(data_e1$text_type) <- named.contr.sum(levels(data_e1$text_type))
print("Contrast matrix for text_type:")
print(contrasts(data_e1$text_type))
# preprocess predictors 
data_e1 <- preprocess(data_e1, PREDICTORS_TO_NORMALIZE)

# iterate through reading measures
for (rm in reading_measures) {
    print(paste("Fitting model for", rm))
    # log transform if cont
    if (LOG_TF & rm %in% CONT_RESP_VARIABLES) {
        # remove 0s
        data_e1_in <- data_e1[data_e1[[rm]] != 0, ]
        data_e1_in[[rm]] <- log(data_e1_in[[rm]])
    } else {
        data_e1_in <- data_e1
    }
    # fit model for formula 1
    form_e1_1 <- paste0(rm, " ~ 1 + (1|subj_id) + text_type")
    # if reading measure is continuous, use lmer
    if (rm %in% CONT_RESP_VARIABLES) {

        reg_model_e1_1 <- lmer(form_e1_1, data = data_e1_in)
        effects_e1_1 <- data.frame(summary(reg_model_e1_1)$coefficients[-1, c("Estimate", "Pr(>|t|)", "Std. Error")])
        colnames(effects_e1_1)[2] <- "pval"
    } else {
        reg_model_e1_1 <- glmer(form_e1_1, data = data_e1_in, family = binomial)
        effects_e1_1 <- data.frame(summary(reg_model_e1_1)$coefficients[-1, c("Estimate", "Pr(>|z|)", "Std. Error")])
        colnames(effects_e1_1)[2] <- "pval"
    }
    # print effects
    #print(effects_e1_1)
    effects_e1_1$effect <- rownames(effects_e1_1)
    # move the effect to first column
    effects_e1_1 <- effects_e1_1[, c(ncol(effects_e1_1), 1:(ncol(effects_e1_1)-1))]
    row.names(effects_e1_1) <- NULL
    # add reading measure info
    effects_e1_1$reading_measure <- rm
    # add all results
    results_e1_1 <- rbind(results_e1_1, effects_e1_1)

    # fit model for formula 2
    form_e1_2 <- paste0(rm, " ~ 1 + (1|subj_id) + word_length + log_lex_freq + ", surp_predictor, " + text_type")
    # if reading measure is continuous, use lmer
    if (rm %in% CONT_RESP_VARIABLES) {

        reg_model_e1_2 <- lmer(form_e1_2, data = data_e1_in)
        effects_e1_2 <- data.frame(summary(reg_model_e1_2)$coefficients[-1, c("Estimate", "Pr(>|t|)", "Std. Error")])
        colnames(effects_e1_2)[2] <- "pval"
    } else {
        reg_model_e1_2 <- glmer(form_e1_2, data = data_e1_in, family = binomial)
        effects_e1_2 <- data.frame(summary(reg_model_e1_2)$coefficients[-1, c("Estimate", "Pr(>|z|)", "Std. Error")])
        colnames(effects_e1_2)[2] <- "pval"
    }
    effects_e1_2$effect <- rownames(effects_e1_2)
    # move the effect to first column
    effects_e1_2 <- effects_e1_2[, c(ncol(effects_e1_2), 1:(ncol(effects_e1_2)-1))]
    row.names(effects_e1_2) <- NULL
    # add reading measure info
    effects_e1_2$reading_measure <- rm
    # add all results
    results_e1_2 <- rbind(results_e1_2, effects_e1_2)

    # print effects of e1_1 and e1_2
    print(effects_e1_1)
    print(effects_e1_2)

}

# check significance
results_e1_1$significance <- is_significant(results_e1_1$pval)
results_e1_2$significance <- is_significant(results_e1_2$pval)

# save results in experiment 1 directory 
write.csv(results_e1_1, "results/e1/text_types_effects_e1_1.csv", row.names = FALSE)
write.csv(results_e1_2, "results/e1/text_types_effects_e1_2.csv", row.names = FALSE)

# plot the results 
# check if a plots directory exists in experiment 1 directory
if (!dir.exists("results/e1/plots")) {
    dir.create("results/e1/plots")
}

# read in results
results_e1_1 <- read.csv("results/e1/text_types_effects_e1_1.csv")
results_e1_2 <- read.csv("results/e1/text_types_effects_e1_2.csv")

# remove "text_type" and "_vs_grandmean" from the effect column
results_e1_1$effect <- gsub("text_type", "", results_e1_1$effect)
results_e1_1$effect <- gsub("_vs_grandmean", "", results_e1_1$effect)
results_e1_2$effect <- gsub("text_type", "", results_e1_2$effect)
results_e1_2$effect <- gsub("_vs_grandmean", "", results_e1_2$effect)

# re-name the values in effect column
# article_synopsis: Article synopsis; summarization: Summarization; non-fiction: Non-fiction; fiction: Fiction, poetry: Poetry
results_e1_1$effect <- gsub("article_synopsis", "Article synopsis", results_e1_1$effect)
results_e1_1$effect <- gsub("summarization", "Summarization", results_e1_1$effect)
results_e1_1$effect <- gsub("non-fiction", "Non-fiction", results_e1_1$effect)
results_e1_1$effect <- gsub("fiction", "Fiction", results_e1_1$effect)
results_e1_1$effect <- gsub("poetry", "Poetry", results_e1_1$effect)
results_e1_2$effect <- gsub("article_synopsis", "Article synopsis", results_e1_2$effect)
results_e1_2$effect <- gsub("summarization", "Summarization", results_e1_2$effect)
results_e1_2$effect <- gsub("non-fiction", "Non-fiction", results_e1_2$effect)
results_e1_2$effect <- gsub("fiction", "Fiction", results_e1_2$effect)
results_e1_2$effect <- gsub("poetry", "Poetry", results_e1_2$effect)

# re-name the values in reading_measures column
# Fix: Fixated; FPReg: First-pass regression; FPRT: First-pass reading time;
# TFT: Total fixation time; RRT: Re-reading time; RPD_inc: Inclusive regression path duration
results_e1_1$reading_measure <- gsub("Fix", "Fixated", results_e1_1$reading_measure)
results_e1_1$reading_measure <- gsub("FPReg", "First-pass regression", results_e1_1$reading_measure)
results_e1_1$reading_measure <- gsub("FPRT", "First-pass reading time", results_e1_1$reading_measure)
results_e1_1$reading_measure <- gsub("TFT", "Total fixation time", results_e1_1$reading_measure)
results_e1_1$reading_measure <- gsub("RRT", "Re-reading time", results_e1_1$reading_measure)
results_e1_1$reading_measure <- gsub("RPD_inc", "Regression path duration", results_e1_1$reading_measure)
results_e1_2$reading_measure <- gsub("Fix", "Fixated", results_e1_2$reading_measure)
results_e1_2$reading_measure <- gsub("FPReg", "First-pass regression", results_e1_2$reading_measure)
results_e1_2$reading_measure <- gsub("FPRT", "First-pass reading time", results_e1_2$reading_measure)
results_e1_2$reading_measure <- gsub("TFT", "Total fixation time", results_e1_2$reading_measure)
results_e1_2$reading_measure <- gsub("RRT", "Re-reading time", results_e1_2$reading_measure)
results_e1_2$reading_measure <- gsub("RPD_inc", "Regression path duration", results_e1_2$reading_measure)


# plot all reading measures in one plot (colour-coded)
ggplot(data = results_e1_1, aes(x = effect, y = Estimate, shape = significance, color = reading_measure)) + 
    geom_point(position = position_dodge(width = .5), size = 2) +
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) +
    theme(axis.text.x = element_text(angle = 20, hjust = 1, size = 14)) +
    #facet_grid(reading_measure~., scales="free_y") +
    theme(text = element_text(family = "sans")) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(shape = "Significance", color = "Reading measure") +
    scale_shape_manual(values = c(1, 19)) +
    scale_color_brewer(palette = "Dark2") +
    xlab("Effect of text type (sum-contrast coded)") +
    ylab("Coefficient estimate") +
    theme(axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 16), 
            axis.title.y = element_text(size = 16), 
            legend.title = element_text(size = 12), 
            legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), 
            strip.text.y = element_text(size = 10))
ggsave("results/e1/plots/text_type_effects_1_all.pdf", width = 12, height = 10, dpi = 200)

# plot facet-grid reading measure
ggplot(data = results_e1_1, aes(x = effect, y = Estimate, shape = significance, color = reading_measure)) + 
    geom_point(position = position_dodge(width = .5), size = 2) +
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) +
    theme(axis.text.x = element_text(angle = 20, hjust = 1)) +
    facet_wrap(~reading_measure, scales="free_y", ncol=2) +
    theme(text = element_text(family = "sans")) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(shape = "Significance") +
    scale_shape_manual(values = c(1, 19)) +
    scale_color_brewer(palette = "Dark2") +
    guides(color = "none") +
    xlab("Effect of text type (sum-contrast coded)") +
    ylab("Coefficient estimate") +
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"))

# save the two plots of experiment 1 formula 1, text type effects
ggsave("results/e1/plots/text_type_effects_1_panels.pdf", width = 12, height = 16, dpi = 200)


# create one individual plot for each reading measure 
# create dir in e1 plots called rms
if (!dir.exists("results/e1/plots/rms")) {
    dir.create("results/e1/plots/rms")
}

# Pick one color for all plots
my_color <- "#1f78b4"  # A nice teal-blue; can be changed to e.g. "#984ea3" for purple

new_rms <- unique(results_e1_1$reading_measure)

for (rm in new_rms) {
    ggplot(data = results_e1_1[results_e1_1$reading_measure == rm, ], 
           aes(x = effect, y = Estimate, shape = significance)) + 
        geom_point(position = position_dodge(width = .5), size = 2, color = "#1f78b4") + 
        geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), 
                      width = 0.1, position = position_dodge(width = .5), color = "#1f78b4") + 
        geom_hline(yintercept = 0, linetype = "dashed") + 
        scale_shape_manual(values = c(1, 19)) + 
        labs(shape = "Significance", title = rm) + 
        theme_minimal(base_family = "sans") + 
        theme(
            axis.text.x = element_text(angle = 20, hjust = 1, size = 10), 
            axis.text.y = element_text(size = 10),
            axis.title.x = element_text(size = 12), 
            axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), 
            legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), 
            strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"),
            plot.title = element_text(hjust = 0.5, size = 14)
        ) + 
        xlab("Effect of text type (sum-contrast coded)") + 
        ylab("Coefficient estimate")

    ggsave(paste0("results/e1/plots/rms/text_type_effects_e1_", rm, ".pdf"), width = 12, height = 10, dpi = 200)
}


# plot the results for e1_2 (all reading measures in one plot)

# only focus on text-type effects (disregarding the intercept, surprisal, lex freq and word len)
# exclude word_length, log_lex_freq, surprisal_gpt2 from effect column
results_e1_2_plot <- results_e1_2 %>% 
    filter(!effect %in% c("word_length", "log_lex_freq", "surprisal_gpt2"))


ggplot(data = results_e1_2_plot, aes(x = effect, y = Estimate, shape = significance, color = reading_measure)) + 
    geom_point(position = position_dodge(width = .5), size = 2) +
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) +
    theme(axis.text.x = element_text(angle = 20, hjust = 1)) +
    #facet_grid(reading_measure~., scales="free_y") +
    theme(text = element_text(family = "sans")) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(shape = "Significance", color = "Reading measure") +
    scale_shape_manual(values = c(1, 19)) +
    scale_color_brewer(palette = "Dark2") +
    xlab("Effect of text type (sum-contrast coded)") +
    ylab("Coefficient estimate") +
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10))
ggsave("results/e1/plots/text_type_effects_2_all.pdf", width = 12, height = 10, dpi = 200)


ggplot(data = results_e1_2_plot, aes(x = effect, y = Estimate, shape = significance, color = reading_measure)) + 
    geom_point(position = position_dodge(width = .5), size = 2) +
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) +
    theme(axis.text.x = element_text(angle = 20, hjust = 1)) +
    facet_wrap(~reading_measure, scales="free_y", ncol=2) +
    theme(text = element_text(family = "sans")) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(shape = "Significance") +
    scale_shape_manual(values = c(1, 19)) +
    scale_color_brewer(palette = "Dark2") +
    guides(color = "none") +
    xlab("Effect of text type (sum-contrast coded)") +
    ylab("Coefficient estimate") +
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"))

# save the two plots of experiment 1 formula 1, text type effects
ggsave("results/e1/plots/text_type_effects_2_panels.pdf", width = 12, height = 16, dpi = 200)


# plot for each individual reading measure
for (rm in new_rms) {
    ggplot(data = results_e1_2_plot[results_e1_2_plot$reading_measure == rm, ], 
           aes(x = effect, y = Estimate, shape = significance)) + 
        geom_point(position = position_dodge(width = .5), size = 2, color = "#1f78b4") + 
        geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), 
                      width = 0.1, position = position_dodge(width = .5), color = "#1f78b4") + 
        geom_hline(yintercept = 0, linetype = "dashed") + 
        scale_shape_manual(values = c(1, 19)) + 
        labs(shape = "Significance", title = rm) + 
        theme_minimal(base_family = "sans") + 
        theme(
            axis.text.x = element_text(angle = 20, hjust = 1, size = 10), 
            axis.text.y = element_text(size = 10),
            axis.title.x = element_text(size = 12), 
            axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), 
            legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), 
            strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"),
            plot.title = element_text(hjust = 0.5, size = 14)
        ) + 
        xlab("Effect of text type (sum-contrast coded)") + 
        ylab("Coefficient estimate")

    ggsave(paste0("results/e1/plots/rms/text_type_effects_e2_", rm, ".pdf"), width = 12, height = 10, dpi = 200)
}




### Experiment 2 ###
# Relation between text type and decoding strategy
# How do decoding strategy and text type interact in influencing human reading behaivor of machine-generated text?

# including the psycholinguistic predictors, including interaction between decoding strategy and text type
#form_e2 <- paste0(reading_measure, " ~ 1 + (1|subj_id) + word_length + log_lex_freq + ", surp_predictor, " + text_type + decoding_strategy + text_type:decoding_strategy")

results_e2 <- data.frame()

data_e2 <- data
# contrast-code text_type
contrasts(data_e2$text_type) <- named.contr.sum(levels(data_e2$text_type))
# contrast-code decoding_strategy
contrasts(data_e2$decoding_strategy) <- named.contr.sum(levels(data_e2$decoding_strategy))
# print the contrast matrices 
print("Contrast matrix for text_type:")
print(contrasts(data_e2$text_type))
print("Contrast matrix for decoding_strategy:")
print(contrasts(data_e2$decoding_strategy))
# preprocess predictors
data_e2 <- preprocess(data_e2, PREDICTORS_TO_NORMALIZE)

# iterate through reading measures
for (rm in reading_measures) {
    # # if it's not a continuous variable, continue
    # if (!(rm %in% CONT_RESP_VARIABLES)) {
    #     next
    # }
    print(paste("Fitting model for", rm))

    # log transform if cont
    if (LOG_TF & rm %in% CONT_RESP_VARIABLES) {
        # remove 0s
        data_in <- data_e2[data_e2[[rm]] != 0, ]
        data_in[[rm]] <- log(data_in[[rm]])
    } else {
        data_in <- data_e2
    }

    # formula for e2
    form_e2 <- paste0(rm, " ~ 1 + (1|subj_id) + word_length + log_lex_freq + ", surp_predictor, " + text_type + decoding_strategy + text_type:decoding_strategy")

    # if reading measure is continuous, use lmer
    if (rm %in% CONT_RESP_VARIABLES) {
        reg_model_e2 <- lmer(form_e2, data = data_in)
        effects_e2 <- data.frame(summary(reg_model_e2)$coefficients[-1, c("Estimate", "Pr(>|t|)", "Std. Error")])
        colnames(effects_e2)[2] <- "pval"
    } else {
        reg_model_e2 <- glmer(form_e2, data = data_in, family = binomial)
        effects_e2 <- data.frame(summary(reg_model_e2)$coefficients[-1, c("Estimate", "Pr(>|z|)", "Std. Error")])
        colnames(effects_e2)[2] <- "pval"
    }
    # print effects of e2
    print(effects_e2)
    effects_e2$effect <- rownames(effects_e2)
    # move the effect to first column
    effects_e2 <- effects_e2[, c(ncol(effects_e2), 1:(ncol(effects_e2)-1))]
    row.names(effects_e2) <- NULL
    # add reading measure info
    effects_e2$reading_measure <- rm
    # add all results
    results_e2 <- rbind(results_e2, effects_e2)
}

# check significance 
results_e2$significance <- is_significant(results_e2$pval)

# save results in experiment 2 dir
write.csv(results_e2, "results/e2/interaction_effects_e2.csv", row.names = FALSE)


# plot the results
# check if plots dir exists in e2 dir
if (!dir.exists("results/e2/plots")) {
  dir.create("results/e2/plots")
}

# read in the results
results_e2 <- read.csv("results/e2/interaction_effects_e2.csv")

# keep only rows in dataframe where the value in effect column contains a : 
results_e2 <- results_e2[grepl(":", results_e2$effect), ]

# remove "text_type" from strings in effect column
results_e2$effect <- gsub("text_type", "", results_e2$effect)
# remove "decoding_strategy" from strings in effect column
results_e2$effect <- gsub("decoding_strategy", "", results_e2$effect)
# remove "_vs_grandmean" from strings in effect column
results_e2$effect <- gsub("_vs_grandmean", "", results_e2$effect)
# create a column decoding_strategy that has as values the string after the : in the effect column
results_e2$decoding_strategy <- sub(".*:", "", results_e2$effect)
# create a column text_type that has as values the string before the : in the effect column
results_e2$text_type <- sub(":.*", "", results_e2$effect)

# replace : with ' * '
results_e2$effect <- gsub(":", " * ", results_e2$effect)


# re-name the values in text_type column
# article_synopsis: Article synopsis; summarization: Summarization; non-fiction: Non-fiction; fiction: Fiction, poetry: Poetry
results_e2$text_type <- gsub("article_synopsis", "Article synopsis", results_e2$text_type)
results_e2$text_type <- gsub("summarization", "Summarization", results_e2$text_type)
results_e2$text_type <- gsub("non-fiction", "Non-fiction", results_e2$text_type)
results_e2$text_type <- gsub("fiction", "Fiction", results_e2$text_type)
results_e2$text_type <- gsub("poetry", "Poetry", results_e2$text_type)

# re-name the values in the reading_measure column 
# Fix: Fixated; FPReg: First-pass regression; FPRT: First-pass reading time;
# TFT: Total fixation time; RRT: Re-reading time; RPD_inc: Inclusive regression path duration
results_e2$reading_measure <- gsub("Fix", "Fixated", results_e2$reading_measure)
results_e2$reading_measure <- gsub("FPReg", "First-pass regression", results_e2$reading_measure)
results_e2$reading_measure <- gsub("FPRT", "First-pass reading time", results_e2$reading_measure)
results_e2$reading_measure <- gsub("TFT", "Total fixation time", results_e2$reading_measure)
results_e2$reading_measure <- gsub("RRT", "Re-reading time", results_e2$reading_measure)
results_e2$reading_measure <- gsub("RPD_inc", "Regression path duration", results_e2$reading_measure)

# re-name the values in the decoding_strategy column 
# beam_search: Beam search; sampling: Sampling, topk: Top-k, topp: Top-p
results_e2$decoding_strategy <- gsub("beam_search", "Beam search", results_e2$decoding_strategy)
results_e2$decoding_strategy <- gsub("sampling", "Sampling", results_e2$decoding_strategy)
results_e2$decoding_strategy <- gsub("topk", "Top-k", results_e2$decoding_strategy)
results_e2$decoding_strategy <- gsub("topp", "Top-p", results_e2$decoding_strategy)

rms_e2 <- unique(results_e2$reading_measure)

# plot facet-grid 
ggplot(data = results_e2, aes(x = text_type, y = Estimate, shape = significance, color = decoding_strategy)) + 
    geom_point(position = position_dodge(width = .5), size = 2) + 
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
    theme(axis.text.x = element_text(angle = 20, hjust = 1)) + 
    facet_wrap(~reading_measure, scales="free_y", ncol=2) + 
    theme(text = element_text(family = "sans")) + 
    geom_hline(yintercept = 0, linetype = "dashed") + 
    labs(shape = "Significance", color = "Decoding strategy") + 
    scale_shape_manual(values = c(1, 19)) + 
    scale_color_brewer(palette = "Dark2") + 
    xlab("Effect of decoding strategy (sum-contrast coded)") + 
    ylab("Coefficient estimate") + 
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"))

ggsave("results/e2/plots/tt_dec_interactions_all.pdf", width = 12, height = 16, dpi = 200)


if (!dir.exists("results/e2/plots/rms")) {
    dir.create("results/e2/plots/rms")
}

for (rm in rms_e2) {
    ggplot(data = results_e2[results_e2$reading_measure == rm, ], aes(x = text_type, y = Estimate, shape = significance, color = decoding_strategy)) + 
    geom_point(position = position_dodge(width = .5), size = 2) + 
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
    theme(axis.text.x = element_text(angle = 20, hjust = 1)) + 
    #facet_wrap(~text_type, scales="free_y", ncol=2) + 
    theme(text = element_text(family = "sans")) + 
    geom_hline(yintercept = 0, linetype = "dashed") + 
    labs(shape = "Significance", color = "Decoding strategy", title = rm) + 
    scale_shape_manual(values = c(1, 19)) + 
    scale_color_brewer(palette = "Dark2") + 
    xlab("Effect of decoding strategy (sum-contrast coded)") + 
    ylab("Coefficient estimate") + 
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"))
    ggsave(paste("results/e2/plots/rms/tt_dec_interactions_", rm, ".pdf"), width = 12, height = 10, dpi = 200)
}



# read in results e2
results_e2_fixed <- read.csv("results/e2/interaction_effects_e2.csv")

# keep version with only the fixed effects
# remove all rows where effect contains a :
results_e2_fixed <- results_e2_fixed[!grepl(":", results_e2_fixed$effect), ]
# remove "decoding_strategy" from all values in effect
results_e2_fixed$effect <- gsub("decoding_strategy", "", results_e2_fixed$effect)
# remove "text_type" from all values in effect
results_e2_fixed$effect <- gsub("text_type", "", results_e2_fixed$effect)
# remove "_vs_grandmean" from all values in effect
results_e2_fixed$effect <- gsub("_vs_grandmean", "", results_e2_fixed$effect)
# re-name in the effect column:
# beam_search: Beam search; sampling: Sampling, topk: Top-k, topp: Top-p
results_e2_fixed$effect <- gsub("beam_search", "Beam search", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("sampling", "Sampling", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("topk", "Top-k", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("topp", "Top-p", results_e2_fixed$effect)
# rename in the reading measure column
# Fix: Fixated; FPReg: First-pass regression; FPRT: First-pass reading time;
# TFT: Total fixation time; RRT: Re-reading time; RPD_inc: Inclusive regression path duration
results_e2_fixed$reading_measure <- gsub("Fix", "Fixated", results_e2_fixed$reading_measure)
results_e2_fixed$reading_measure <- gsub("FPReg", "First-pass regression", results_e2_fixed$reading_measure)
results_e2_fixed$reading_measure <- gsub("FPRT", "First-pass reading time", results_e2_fixed$reading_measure)
results_e2_fixed$reading_measure <- gsub("TFT", "Total fixation time", results_e2_fixed$reading_measure)
results_e2_fixed$reading_measure <- gsub("RRT", "Re-reading time", results_e2_fixed$reading_measure)
results_e2_fixed$reading_measure <- gsub("RPD_inc", "Regression path duration", results_e2_fixed$reading_measure)
# rename in the effect column
# article_synopsis: Article synopsis; summarization: Summarization; non-fiction: Non-fiction; fiction: Fiction, poetry: Poetry
results_e2_fixed$effect <- gsub("article_synopsis", "Article", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("summarization", "Summarization", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("non-fiction", "Non-Fiction", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("fiction", "Fiction", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("poetry", "Poetry", results_e2_fixed$effect)
# re-name in the effect column
# surprisal_gpt2: Surprisal GPT-2; log_lex_freq: Lexical frequency; word_length: Word length
results_e2_fixed$effect <- gsub("surprisal_gpt2", "Surprisal GPT-2", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("log_lex_freq", "Lexical frequency", results_e2_fixed$effect)
results_e2_fixed$effect <- gsub("word_length", "Word length", results_e2_fixed$effect)



results_e2_fixed$effect <- factor(results_e2_fixed$effect, 
                                 levels = c("Surprisal GPT-2", "Word length", "Lexical frequency", 
                                           "Article", "Summarization", "Non-Fiction", "Fiction", "Poetry", 
                                           "Beam search", "Sampling", "Top-k", "Top-p"))


# Add color grouping
results_e2_fixed$color_group <- "Text type"
results_e2_fixed$color_group[results_e2_fixed$effect %in% c("Surprisal GPT-2", "Word length", "Lexical frequency")] <- "Psycholinguistic\npredictor"
results_e2_fixed$color_group[results_e2_fixed$effect %in% c("Beam search", "Sampling", "Top-k", "Top-p")] <- "Decoding strategy"
results_e2_fixed$color_group <- factor(results_e2_fixed$color_group, levels = c("Psycholinguistic\npredictor", "Text type", "Decoding strategy"))


# plot the fixed effects 
ggplot(data = results_e2_fixed, aes(x = effect, y = Estimate, shape = significance, color = color_group)) + 
    geom_point(position = position_dodge(width = .5), size = 2) + 
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
    theme(axis.text.x = element_text(angle = 40, hjust = 1)) + 
    facet_wrap(~reading_measure, scales="free_y", ncol=2) + 
    theme(text = element_text(family = "sans")) + 
    geom_hline(yintercept = 0, linetype = "dashed") + 
    labs(shape = "Significance", color = "Effect group") + 
    scale_shape_manual(values = c(1, 19)) + 
    scale_color_brewer(palette = "Dark2") + 
    xlab("Effect of decoding strategy (sum-contrast coded)") + 
    ylab("Coefficient estimate") + 
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"))
ggsave("results/e2/plots/fixed_effects.pdf", height = 16, width = 12, dpi = 200)









### Experiment 3 ###
# Which linguistic features best predict reading difficulty across text types?
# Interactions between linguistic features and text types



results_e3 <- data.frame()

data_e3 <- data
# contrast-code text_type
contrasts(data_e3$text_type) <- named.contr.sum(levels(data_e3$text_type))
# preprocess predictors 
data_e3 <- preprocess(data_e3, PREDICTORS_TO_NORMALIZE)

# iterate through reading measures
for (rm in reading_measures) {

    # # if it's not a continuous variable, continue
    # if (!(rm %in% CONT_RESP_VARIABLES)) {
    #     next
    # }

    print(paste("Fitting model for", rm))
    # log transform if cont
    if (LOG_TF & rm %in% CONT_RESP_VARIABLES) {
        # remove 0s
        data_in <- data_e3[data_e3[[rm]] != 0, ]
        data_in[[rm]] <- log(data_in[[rm]])
    } else {
        data_in <- data_e3
    }
    
   # formula for e3
    # including the psycholinguistic predictors and interactions between text type and all psycholinguistic predictors
    form_e3 <- paste0(rm, " ~ 1 + (1|subj_id) + (word_length + log_lex_freq + ", surp_predictor, ") * text_type")
    # if reading measure is continuous, use lmer
    if (rm %in% CONT_RESP_VARIABLES) {
        print(paste("Fitting model for reading measure:", rm, "with formula:", form_e3))
        reg_model_e3 <- lmer(form_e3, data = data_in)
        # Check for convergence issues
        conv_check <- summary(reg_model_e3)$optinfo$conv$lme4$messages
        if (!is.null(conv_check)) {
            print(paste("CONVERGENCE WARNING for reading measure:", rm))
            print(conv_check)
        }
        effects_e3 <- data.frame(summary(reg_model_e3)$coefficients[-1, c("Estimate", "Pr(>|t|)", "Std. Error")])
        colnames(effects_e3)[2] <- "pval"
    } else {
        print(paste("Fitting model for reading measure:", rm, "with formula:", form_e3))
        reg_model_e3 <- glmer(form_e3, data = data_in, family = binomial)
        # Check for convergence issues
        conv_check <- summary(reg_model_e3)$optinfo$conv$lme4$messages
        if (!is.null(conv_check)) {
            print(paste("CONVERGENCE WARNING for reading measure:", rm))
            print(conv_check)
        }
        effects_e3 <- data.frame(summary(reg_model_e3)$coefficients[-1, c("Estimate", "Pr(>|z|)", "Std. Error")])
        colnames(effects_e3)[2] <- "pval"
    }
    # print effects of e3
    print(effects_e3)
    effects_e3$effect <- rownames(effects_e3)
    # move the effect to first column
    effects_e3 <- effects_e3[, c(ncol(effects_e3), 1:(ncol(effects_e3)-1))]
    row.names(effects_e3) <- NULL
    # add reading measure info
    effects_e3$reading_measure <- rm
    # add all results
    results_e3 <- rbind(results_e3, effects_e3)
    
}

# check significance 
results_e3$significance <- is_significant(results_e3$pval)

# save results in experiment 3 directory 
write.csv(results_e3, "results/e3/tt_preds_interactions_e3.csv", row.names = FALSE)

# plot the results
# check if a plots directory exists in experiment 1 directory
if (!dir.exists("results/e3/plots")) {
    dir.create("results/e3/plots")
}

# read in the results 
results_e3 <- read.csv("results/e3/tt_preds_interactions_e3.csv")

# create a dataframe where effect column in results_e3 has only the values 'word_length', log_lex_freq', 'surprisal_gpt2'

results_e3_fixed <- results_e3 %>%
  filter(effect %in% c("word_length", "log_lex_freq", "surprisal_gpt2"))

# keep only rows in dataframe where the value in effect column contains a : 
results_e3 <- results_e3[grepl(":", results_e3$effect), ]
# remove "text_type" from strings in effect column
results_e3$effect <- gsub("text_type", "", results_e3$effect)
# remove "_vs_grandmean" from strings in effect column
results_e3$effect <- gsub("_vs_grandmean", "", results_e3$effect)
# create a column "pl_predictor" that has as value the string before the : in the effect column 
#results_e3$pl_predictor <- substr(results_e3$effect, 1, regmatches(results_e3$effect, ":")[1] - 1)
results_e3$pl_predictor <- sub(":.*", "", results_e3$effect)

# replace : with space 
#results_e3$effect <- gsub(":", " ", results_e3$effect)
# in the effect column, replace everything before : and including : with ""
results_e3$effect <- sub(".*:", "", results_e3$effect)

# re-name the values in effect column
# article_synopsis: Article synopsis; summarization: Summarization; non-fiction: Non-fiction; fiction: Fiction, poetry: Poetry
results_e3$effect <- gsub("article_synopsis", "Article synopsis", results_e3$effect)
results_e3$effect <- gsub("summarization", "Summarization", results_e3$effect)
results_e3$effect <- gsub("non-fiction", "Non-fiction", results_e3$effect)
results_e3$effect <- gsub("fiction", "Fiction", results_e3$effect)
results_e3$effect <- gsub("poetry", "Poetry", results_e3$effect)

# re-name the values in reading_measures column
# Fix: Fixated; FPReg: First-pass regression; FPRT: First-pass reading time;
# TFT: Total fixation time; RRT: Re-reading time; RPD_inc: Inclusive regression path duration
results_e3$reading_measure <- gsub("Fix", "Fixated", results_e3$reading_measure)
results_e3$reading_measure <- gsub("FPReg", "First-pass regression", results_e3$reading_measure)
results_e3$reading_measure <- gsub("FPRT", "First-pass reading time", results_e3$reading_measure)
results_e3$reading_measure <- gsub("TFT", "Total fixation time", results_e3$reading_measure)
results_e3$reading_measure <- gsub("RRT", "Re-reading time", results_e3$reading_measure)
results_e3$reading_measure <- gsub("RPD_inc", "Regression path duration", results_e3$reading_measure)

# re-name the other pl_predictors 
# word_length: Word length; log_lex_freq: Lexical frequency; surprisal_gpt2: Surprisal GPT-2
results_e3$pl_predictor <- gsub("word_length", "Word length", results_e3$pl_predictor)
results_e3$pl_predictor <- gsub("log_lex_freq", "Lexical frequency", results_e3$pl_predictor)
results_e3$pl_predictor <- gsub("surprisal_gpt2", "Surprisal GPT-2", results_e3$pl_predictor)


# plot facet-grid for reading measures and all predictors in one panel 
ggplot(data = results_e3, aes(x = effect, y = Estimate, shape = significance, color = pl_predictor)) + 
    geom_point(position = position_dodge(width = .5), size = 2) + 
    geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
    theme(axis.text.x = element_text(angle = 20, hjust = 1)) + 
    facet_wrap(~reading_measure, scales="free_y", ncol=2) + 
    theme(text = element_text(family = "sans")) + 
    geom_hline(yintercept = 0, linetype = "dashed") + 
    labs(shape = "Significance", color = "Psycholinguistic predictor") + 
    scale_shape_manual(values = c(1, 19)) + 
    scale_color_brewer(palette = "Dark2") + 
    #guides(color = "none") + 
    xlab("Interaction effect of text type with psycholinguistic predictors") + 
    ylab("Coefficient estimate") + 
    theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
            axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
            legend.title = element_text(size = 12), legend.text = element_text(size = 12),
            strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
            panel.spacing.y = unit(1.5, "cm"))

# save the plot of experiment 3
ggsave("results/e3/plots/text_type_effects_e3_panels.pdf", width = 12, height = 16, dpi = 200)

# create dir in e3 plots called rms
if (!dir.exists("results/e3/plots/rms")) {
    dir.create("results/e3/plots/rms")
}

# create one plot for each reading measure individually 
new_rms <- unique(results_e3$reading_measure)
for (rm in new_rms) {
    ggplot(data = results_e3[results_e3$reading_measure == rm, ], aes(x = pl_predictor, y = Estimate, shape = significance, color = pl_predictor)) + 
        geom_point(position = position_dodge(width = .5), size = 2) + 
        geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
        theme(axis.text.x = element_text(angle = 20, hjust = 1)) + 
        facet_wrap(~effect, scales="free_y", ncol=2) + 
        theme(text = element_text(family = "sans")) + 
        geom_hline(yintercept = 0, linetype = "dashed") + 
        labs(shape = "Significance", color = "Psycholinguistic predictor", title = rm) + 
        scale_shape_manual(values = c(1, 19)) + 
        scale_color_brewer(palette = "Dark2") + 
        guides(color = "none") +  # Remove color legend since it's redundant with x-axis
        xlab("Psycholinguistic predictor") + 
        ylab("Coefficient estimate") + 
        # create title containing reading measure
        theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
                axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
                legend.title = element_text(size = 12), legend.text = element_text(size = 12),
                strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
                panel.spacing.y = unit(1.5, "cm"),
                plot.title = element_text(size = 14, hjust = 0.5))

    ggsave(paste0("results/e3/plots/rms/text_type_effects_e3_panels_", rm, ".pdf"), width = 12, height = 12, dpi = 200)
}

# one plot for each rm but no panels
for (rm in new_rms) {
    ggplot(data = results_e3[results_e3$reading_measure == rm, ], aes(x = effect, y = Estimate, shape = significance, color = pl_predictor)) + 
        geom_point(position = position_dodge(width = .5), size = 2) + 
        geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
        theme(axis.text.x = element_text(angle = 20, hjust = 1)) + 
        #facet_wrap(~effect, scales="free_y", ncol=2) + 
        theme(text = element_text(family = "sans")) + 
        geom_hline(yintercept = 0, linetype = "dashed") + 
        labs(shape = "Significance", color = "Psycholinguistic predictor", title = rm) + 
        scale_shape_manual(values = c(1, 19)) + 
        scale_color_brewer(palette = "Dark2") + 
        #guides(color = "none") +  # Remove color legend since it's redundant with x-axis
        xlab("Psycholinguistic predictor") + 
        ylab("Coefficient estimate") + 
        # create title containing reading measure
        theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
                axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
                legend.title = element_text(size = 12), legend.text = element_text(size = 12),
                strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
                panel.spacing.y = unit(1.5, "cm"),
                plot.title = element_text(size = 14, hjust = 0.5))

    ggsave(paste0("results/e3/plots/rms/text_type_effects_e3_all_", rm, ".pdf"), width = 12, height = 12, dpi = 200)
}



# plot the fixed effects by reading measure

# re-name the values in effect column
# article_synopsis: Article synopsis; summarization: Summarization; non-fiction: Non-fiction; fiction: Fiction, poetry: Poetry
results_e3_fixed$effect <- gsub("article_synopsis", "Article synopsis", results_e3_fixed$effect)
results_e3_fixed$effect <- gsub("summarization", "Summarization", results_e3_fixed$effect)
results_e3_fixed$effect <- gsub("non-fiction", "Non-fiction", results_e3_fixed$effect)
results_e3_fixed$effect <- gsub("fiction", "Fiction", results_e3_fixed$effect)
results_e3_fixed$effect <- gsub("poetry", "Poetry", results_e3_fixed$effect)

# re-name the values in reading_measures column
# Fix: Fixated; FPReg: First-pass regression; FPRT: First-pass reading time;
# TFT: Total fixation time; RRT: Re-reading time; RPD_inc: Inclusive regression path duration
results_e3_fixed$reading_measure <- gsub("Fix", "Fixated", results_e3_fixed$reading_measure)
results_e3_fixed$reading_measure <- gsub("FPReg", "First-pass regression", results_e3_fixed$reading_measure)
results_e3_fixed$reading_measure <- gsub("FPRT", "First-pass reading time", results_e3_fixed$reading_measure)
results_e3_fixed$reading_measure <- gsub("TFT", "Total fixation time", results_e3_fixed$reading_measure)
results_e3_fixed$reading_measure <- gsub("RRT", "Re-reading time", results_e3_fixed$reading_measure)
results_e3_fixed$reading_measure <- gsub("RPD_inc", "Regression path duration", results_e3_fixed$reading_measure)

# re-name the other pl_predictors 
# word_length: Word length; log_lex_freq: Lexical frequency; surprisal_gpt2: Surprisal GPT-2
results_e3_fixed$effect <- gsub("word_length", "Word length", results_e3_fixed$effect)
results_e3_fixed$effect <- gsub("log_lex_freq", "Lexical frequency", results_e3_fixed$effect)
results_e3_fixed$effect <- gsub("surprisal_gpt2", "Surprisal GPT-2", results_e3_fixed$effect)

new_rms <- unique(results_e3_fixed$reading_measure)
ggplot(data = results_e3_fixed, aes(x = effect, y = Estimate, shape = significance, color = reading_measure)) + 
        geom_point(position = position_dodge(width = .5), size = 2) + 
        geom_errorbar(aes(ymin = Estimate - Std..Error, ymax = Estimate + Std..Error), width = 0.1, position = position_dodge(width = .5)) + 
        theme(axis.text.x = element_text(angle = 20, hjust = 1)) + 
        #facet_wrap(~effect, scales="free_y", ncol=2) + 
        theme(text = element_text(family = "sans")) + 
        geom_hline(yintercept = 0, linetype = "dashed") + 
        labs(shape = "Significance", color = "Reading measure") + 
        scale_shape_manual(values = c(1, 19)) + 
        scale_color_brewer(palette = "Dark2") + 
        #guides(color = "none") +  # Remove color legend since it's redundant with x-axis
        xlab("Psycholinguistic predictor") + 
        ylab("Coefficient estimate") + 
        # create title containing reading measure
        theme(axis.text.x = element_text(size = 10), axis.text.y = element_text(size = 10), 
                axis.title.x = element_text(size = 12), axis.title.y = element_text(size = 12), 
                legend.title = element_text(size = 12), legend.text = element_text(size = 12),
                strip.text.x = element_text(size = 10), strip.text.y = element_text(size = 10),
                panel.spacing.y = unit(1.5, "cm"),
                plot.title = element_text(size = 14, hjust = 0.5))
ggsave("results/e3/plots/pl_fixed_effects.pdf", width = 12, height = 16, dpi = 200)
