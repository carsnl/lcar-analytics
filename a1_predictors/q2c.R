# Import libraries
library(ggplot2)
library(dplyr)
library(tidyr)
library(reshape2)

# Individual data
rm(list = ls())
set.seed(32238436)
VCData = read.csv("WVSExtract.csv")
VC = VCData[sample(1:nrow(VCData),50000, replace=FALSE),]
VC = VC[,c(1:6, sort(sample(7:46,17, replace = FALSE)), 47:53, sort(sample(54:69,10, replace = FALSE)))]

VC[VC < 0] <- NA # Replace negative response codes

VC <- VC %>% 
  mutate(Country = case_when( # Group by country
    Country == "AUS" ~ "AUS", 
    TRUE ~ "OTHER"
  ))

### Predictors for OTHER ###
# Correlation
VC_cor <- VC[,c(1:26,28,31:40)]
VC_cor <- VC_cor[VC_cor$Country != "AUS", ]
cor_matrix <- cor(VC_cor[,c(2:27)], VC_cor[,c(28:37)], use = "pairwise.complete.obs")
cor_long <- melt(cor_matrix)
colnames(cor_long) <- c("Predictor", "Confidence", "Cor")

# Identify lowest p-value for each confidence level (best predictor)
cor_long <- cor_long %>%
  group_by(Confidence) %>%
  mutate(
    Rank = rank(-abs(Cor), ties.method = "first"),
  )

limit <- max(abs(cor_long$Cor), na.rm = TRUE)
ggplot(cor_long, aes(x = Predictor, y = Confidence, fill = Cor)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(
    low = "blue", mid = "white", high = "red", 
    midpoint = 0, 
    limit = c(-limit, limit),
    name = "Correlation"
  ) +
  labs(
    title = "Correlation between Predictors and Confidence Level in Social Organisations in Other Countries",
    x = "Predictors",
    y = "Social Organisations"
  ) +
  geom_text(
    aes(label = ifelse(Rank <= 3, Rank, "")), # Or replace label with "Cor"
    color = "#292929",
    size = 5
  ) +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  ) +
  coord_fixed()

# Linear regression
VC_Other <- VC[VC$Country != "AUS",]
VC_Other$Country <- NULL

VC_Other$MF <- factor(VC_Other$MF, exclude = NA)
contrasts(VC_Other$MF) <- contr.treatment(length(levels(VC_Other$MF)))
VC_Other$Edu <- factor(VC_Other$Edu, exclude = NA)
contrasts(VC_Other$Edu) <- contr.treatment(length(levels(VC_Other$Edu)))
VC_Other$Employment <- factor(VC_Other$Employment, exclude = NA)
contrasts(VC_Other$Employment) <- contr.treatment(length(levels(VC_Other$Employment)))

p_all <- data.frame( # Store p-values of all confidence-predictor pairs
  Confidence = c(),
  Predictor = c(),
  P.Level = c(),
  Residual.Median = c(), # Diagnostics
  R.Squared = c(),
  F.P.Value = c() # p-value of F-statistic
)

# Get p-value for each confidence-predictor pair
for (i in 30:39) { # Confidence columns
  confidence <- names(VC_Other)[i]
  predictors <- names(VC_Other)[1:29] # Predictor columns
  
  formula <- as.formula(paste(confidence, "~", paste(predictors, collapse = " + ")))
  model <- lm(formula, data = VC_Other)
  
  s <- summary(model)
  coeff <- s$coefficients[-1,]  # Exclude intercept
  for (j in 1:nrow(coeff)) {
    pair <- data.frame(
      Confidence = confidence,
      Predictor = rownames(coeff)[j],
      P.Level = coeff[j, 4],
      Residual.Median = median(model$residuals),
      R.Squared = s$r.squared,
      F.P.Value = pf(
        s$fstatistic[1], 
        s$fstatistic[2], 
        s$fstatistic[3], 
        lower.tail=FALSE
      )
    )
    
    p_all <- rbind(p_all, pair)
  }
}

# How many % of predictor-confidence pairs are statistically significant?
nrow(p_all[p_all$P.Level < 0.001, ])/ # At P < 0.001 level
  (length(unique(p_all$Confidence)) * length(unique(p_all$Predictor)))

# Identify lowest p-value for each confidence level (best predictor)
p_all <- p_all %>%
  group_by(Confidence) %>%
  mutate(
    Rank = rank(P.Level),
  )
p_all <- p_all[p_all$Rank <= 3, ] # Only show top predictors, comment for full heatmap

# p-value heatmap
ggplot(p_all, aes(x = Predictor, y = Confidence, fill = pmin(-log10(P.Level), 100))) +
  geom_tile(color = "white") +
  geom_text(
    aes(label = ifelse(Rank <= 3, Rank, "")),
    color = "#292929",
    size = 5
  ) +
  scale_fill_gradientn(
    colors = c("#FFFFFF", "#ff8787", "#fa5252", "#e03131", "#c92a2a"),  # Light to dark
    name = "-log(p-value)",
    breaks = c(0, 25, 50, 75, 100),
    limits = c(0, 100)
  ) +
  labs(
    title = "Significance of Predictors in Predicting Confidence in Social Organisations in Other Countries",
    x = "Predictors",
    y = "Confidence"
  ) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.title = element_text(size = 10, hjust = 0.5),
    legend.direction = "vertical",
    legend.box.just = "center",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
  ) +
  coord_fixed()

# Diagnostics for all models
diag <- p_all %>%
  group_by(Confidence) %>%
  summarise(
    # NOTE: Technically, for all predictor-confidence pairs
    # belonging to the same model in p_all, 
    # stores the same metric values (repeatedly)
    # So, mean() has no effect
    Residual.Median = round(mean(Residual.Median, na.rm = TRUE),2),
    R.Squared = round(mean(R.Squared, na.rm = TRUE),2),
    F.P.Value = round(mean(F.P.Value, na.rm = TRUE),2)
  )
diag <- melt(diag, id = "Confidence")
colnames(diag) <- c("Confidence", "Metric", "Value")

ggplot(diag, aes(x = Confidence, y = Value, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.6) +
  geom_text(
    aes(label = Value),
    size = 2.5,
    position = position_dodge(width = .6),
    vjust = -0.4
  ) +
  labs(
    title = "Diagnostics for Fitted Models (Other Countries)",
    x = "Model",
    y = NULL,
    fill = "Metric"
  ) +
  scale_fill_manual(
    values = c(
      "Residual.Median" = "#ffa600",
      "R.Squared" = "#003f5c",
      "F.P.Value" = "#bc5090"
    ),
    labels = c(
      "Residual.Median" = "Median of Residuals",
      "R.Squared" = "Multiple R-squared",
      "F.P.Value" = "P-value of F-statistic"
    )) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.title = element_text(size = 10, hjust = 0.5),
    legend.direction = "vertical",
    legend.box.just = "center",
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )