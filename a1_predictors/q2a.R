# Import libraries
library(ggplot2)
library(dplyr)
library(reshape2)

# Individual data
rm(list = ls())
set.seed(32238436)
VCData = read.csv("WVSExtract.csv")
VC = VCData[sample(1:nrow(VCData),50000, replace=FALSE),]
VC = VC[,c(1:6, 
           sort(sample(7:46,17, replace = FALSE)), 
           47:53, 
           sort(sample(54:69,10, replace = FALSE)))]

VC[VC < 0] <- NA # Replace negative codes

# Tidy and convert data to long form for plotting
VC_tidy <- function(df) {
  df <- df %>%
    mutate(Country = case_when(
      Country == "AUS" ~ "AUS", # Group by country
      TRUE ~ "OTHER"
    ))
  df <- melt(df, id = c("Country")) # To long form
  colnames(df) <- c("Country", "Field", "Rating")
  df <- df[!is.na(df$Rating), ]
  return(df)
}

# Convert factors
VC_convert_factors <- function(df) {
  df$MF <- factor(df$MF)
  df$Edu <- factor(df$Edu)
  df$Employment <- factor(df$Employment)
  return(df)
}

# Group by countries (Aus and Others)
VC_grouped <- VC_tidy(VC)

### 2(a) - Demographics ###
# Age
VC_grouped_age <- VC_grouped[VC_grouped$Field == "Age", ]
# AUS mean age
mean(VC_grouped_age$Rating[VC_grouped_age$Country == "AUS"])
# Other countries mean age
mean(VC_grouped_age$Rating[VC_grouped_age$Country == "OTHER"])

ggplot(VC_grouped_age, aes(x = Field, y = Rating)) +
  geom_boxplot(aes(fill = Country), width = 0.4) +
  scale_fill_manual(values = c("AUS" = "#574dbd", "OTHER" = "#ffa600")) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 19,
    size = 2,
    color = "#ff0000"
  ) +
  facet_wrap(~ Country) +
  labs(
    title = "Age of Respondents by Country (Australia vs. Others)",
    x = NULL,
    y = NULL
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_blank(),
    panel.spacing = unit(50, "pt"),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )

# Education
VC_grouped_mf <- VC_grouped[VC_grouped$Field == "Edu",]
edu_prop <- as.data.frame(table(VC_grouped_mf$Country, VC_grouped_mf$Rating))
colnames(edu_prop) <- c("Country", "Edu", "Count")

ggplot(edu_prop, aes(x = Country, y = Count, fill = Edu)) +
  geom_bar(stat = "identity", position = "fill", width = 0.2) +
  labs(
    title = "Distribution of Education Levels by Country",
    x = NULL,
    y = "Proportion",
    fill = "Edu"
  ) +
  scale_fill_manual(
    name = "Edu",
    values = c(
      "0" = "#a10800",
      "1" = "#CC2F00",
      "2" = "#DB6600",
      "3" = "#E39E00",
      "4" = "#76B80D",
      "5" = "#007668",
      "6" = "#006486",
      "7" = "#007CB5",
      "8" = "#465AB2",
      "9" = "#6D47B1",
      "10" = "#873B9C"
    )
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )

# Sex
VC_grouped_mf <- VC_grouped[VC_grouped$Field == "MF",]
mf_prop <- as.data.frame(table(VC_grouped_mf$Country, VC_grouped_mf$Rating))
colnames(mf_prop) <- c("Country", "Sex", "Count")

ggplot(mf_prop, aes(x = Country, y = Count, fill = Sex)) +
  geom_bar(stat = "identity", position = "fill", width = 0.2) +
  labs(
    title = "Distribution of Respondent Sex by Country",
    x = NULL,
    y = "Proportion",
    fill = "Sex"
  ) +
  scale_fill_manual(
    name = "Sex",
    values = c("1" = "#1f77b4", "2" = "#ff6361"),
    labels = c("1" = "Male", "2" = "Female")
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )

# Selected confidence fields to analyse
VC_grouped_c <- VC_grouped[VC_grouped$Field 
                             %in% c(
                               "CPress",
                               "CPolice",
                               "CGovernment",
                               "CElections",
                               "CMajCompanies"
                             ),]

# Plot confidences
ggplot(VC_grouped_c, aes(x = Country, y = Rating)) +
  geom_boxplot(aes(fill = Country), width = 0.4) +
  scale_fill_manual(values = c("AUS" = "#574dbd", "OTHER" = "#ffa600")) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3,
    color = "#ff0000"
  ) +
  facet_wrap(~ Field, ncol = 5) +
  labs(
    title = "Selected Confidence in Social Organisations by Country (Australia vs. Others)",
    x = NULL,
    y = NULL
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )

# Selected predictors to analyse
VC_grouped_p <- VC_grouped[VC_grouped$Field 
                             %in% c(
                               "TFamily",
                               "TKnow",
                               "TMeet",
                               "VFamily",
                               "HSatLife",
                               "HIncome",
                               "SJob",
                               "STOpportunity",
                               "STWorld",
                               "PRadio",
                               "PEmail",
                               "PDemCurrent",
                               "PSatistied"
                             ),]

# Plot predictors
ggplot(VC_grouped_p, aes(x = Country, y = Rating)) +
  geom_boxplot(aes(fill = Country), width = 0.4) +
  scale_fill_manual(values = c("AUS" = "#574dbd", "OTHER" = "#ffa600")) +
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,
    size = 3,
    color = "#ff0000"
  ) +
  facet_wrap(~ Field, ncol = 6) +
  scale_y_continuous(breaks = seq(0, 10, by = 1)) +
  labs(
    title = "Selected Predictor Ratings by Country (Australia vs. Others)",
    x = NULL,
    y = NULL
  ) +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text.x = element_blank(),
    panel.spacing = unit(15, "pt"),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )
