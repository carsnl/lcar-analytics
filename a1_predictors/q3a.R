# External data
rm(list = ls())
set.seed(32238436)
ind = read.csv("data.csv") # External data
VCData = read.csv("WVSExtract.csv")

# Find common countries between individual and external data
base_countries <- unique(VCData$Country)
rownames(ind) <- ind$Country
ind <- ind[rownames(ind) %in% base_countries, ]

# Tidy
#ind$Country <- NULL
ind[] <- lapply(ind, function(indicator) {
  indicator <- as.numeric(indicator) # Convert column to numeric
  indicator[is.na(indicator)] <- mean(indicator, na.rm = TRUE) # Replace NA with mean(col)
  return(indicator)
})
ind <- scale(ind)

# Fit
fit <- hclust(dist(ind), "ave")
dend_fit <- as.dendrogram(fit)
cut = cutree(fit, k = 30)

# Highlight "AUS" label, and its cluster
aus_cluster <- cut["AUS"]
col_label <- function(n) {
  if (is.leaf(n)) {
    a <- attributes(n)
    cluster <- cut[a$label]
    
    # Point colour for AUS cluster
    if (cluster == aus_cluster) {
      point_colour <- "#cc1818" # AUS cluster
    } else {
      point_colour <- "black" # Others
    }

    # Label colour for AUS
    if (a$label == "AUS") {
      label_colour <- "#cc1818" # AUS
      label_bold <- 2
    } else {
      label_colour <- "black" # Others
      label_bold <- 1
    }
    
    attr(n, "nodePar") <- list(
      lab.col = label_colour,
      col = point_colour,
      pch = 20,
      cex = 1.4,
      lab.cex = 0.8,
      lab.font = label_bold
    )
  }
  return(n)
}

dend_fit_labelled <- dendrapply(dend_fit, col_label)

plot(dend_fit_labelled, cex = 0.5, 
     main = "Dendrogram from Hierarchical Clustering of Select Countries", 
     ylab = "Height",
     xlab = "Countries", 
     sub = ""
)
#rect.hclust(fit, k = 30, border = "#545454")

# Annotate AUS cluster
text(
  x = 60, 
  y = 3.8,
  cex = 0.8,
  font = 2,
  col = "black",
  labels = "Red countries belong to\nthe same cluster as AUS,\nwhen k = 30"
)
