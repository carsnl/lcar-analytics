# Import libraries
library(ggplot2)
library(reshape2)
library(dplyr)

# Individual data
rm(list = ls())
set.seed(32238436)
VCData = read.csv("WVSExtract.csv")
VC = VCData[sample(1:nrow(VCData),50000, replace=FALSE),]
VC = VC[,c(1:6, 
           sort(sample(7:46,17, replace = FALSE)), 
           47:53, 
           sort(sample(54:69,10, replace = FALSE)))]

# Dimensions
dim(VC)

# Data types
str(VC)

# Identify unique countries
length(table(VC$Country))

# Check for missing data
VC_na <- VC
VC_na <- as.data.frame(colSums(is.na(VC)))
colnames(VC_na) <- c("Freq. NA")
VC_na

# Investigate negative values
VC_long <- VC
VC_long$Country <- NULL
VC_long <- melt(VC_long, # To long form
                variable.name = "Field", 
                value.name = "Rating")

VC_long <- VC_long %>%
  mutate(Code = case_when( # Categorise negative codes
    Rating >= 0 ~ "Valid",
    Rating == -1 ~ "Do not know",
    Rating == -2 ~ "Refuse",
    Rating == -3 ~ "Not applicable",
    Rating == -4 ~ "Not asked",
    Rating == -5 ~ "Missing"
  )
)

VC_negative <- VC_long[VC_long$Code != "Valid",] # Negative codes only

# Select confidence columns
VC_negative_select <- VC_negative[VC_negative$Field 
                             %in% c(
                               "TFamily",
                               "VFamily",
                               "HSatLife",
                               "SJob",
                               "EPrivate",
                               "PIAB",
                               "PSatisfied",
                               "CArmedForces",
                               "CPress",
                               "CPolice",
                               "CCourts",
                               "CGovernment",
                               "CPParties",
                               "CCivilService",
                               "CUniversities",
                               "CElections",
                               "CMajCompanies"
                             ),]

# Stacked bar plot to visualise negative codes
ggplot(VC_negative_select, aes(fill=Code, x=Field)) + 
  geom_bar(position = "stack", stat = "count", width = 0.5) +
  labs(
    title = "Frequency of Negative Survey Response Codes for Select Data Fields",
    fill = "Code",
    x = "Field",
    y = "Count"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, .05)),
    breaks = seq(0, 3000, by = 500),
  ) +
  scale_fill_manual(
    values = c(
      "Do not know" = "#ffa600",
      "Refuse" = "#003f5c",
      "Not applicable" = "#bc5090",
      "Not asked" = "#58508d",
      "Missing" = "#ff6361"
    )
  ) +
  theme(
    axis.text.x = element_text(angle=45, hjust=1, size=8),
    plot.title = element_text(hjust = 0.5),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
    panel.grid.minor.y = element_line(colour = "grey")
  )

# Distribution of numerical data fields
VC_range <- VC
VC_range$Age <- NULL
VC_range$Country <- NULL

VC_range[VC_range < 0] <- NA # Replace negative codes with NA
VC_long <- melt(VC_range, # To long form
                variable.name = "Field", 
                value.name = "Rating")
VC_long <- VC_long[!is.na(VC_long$Rating), ]

VC_summary <- VC_long %>% 
  group_by(Field) %>% 
  summarise(lower = min(Rating), upper = max(Rating), m = median(Rating))

ggplot(VC_summary, aes(x = Field, y = m)) +
  geom_pointrange(
    aes(ymin = lower, ymax = upper), 
    linewidth = 1,
    color = "#003f5c") +
  geom_errorbar(
    aes(ymin = lower, ymax = upper), 
    linewidth = 1,
    width = 0.5, 
    color = "#003f5c") +
  labs(
    title = "Range and Median for each Data Field",
    x = "Field",
    y = "Rating"
  ) +
  scale_y_continuous(breaks = seq(0, 10, by = 1)) +
  theme(
    axis.text.x = element_text(angle=45, hjust=1, size=8),
    plot.title = element_text(hjust = 0.5),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA),
    panel.grid.major.y = element_line(colour = "grey"),
  )