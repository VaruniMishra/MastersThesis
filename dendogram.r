install.packages("ggdendro")
install.packages("dendextend")


library(ggplot2)
library(ggdendro)
library(dendextend)

library(RColorBrewer)
library(grDevices)

data <- read.csv("Dendrogram data.csv")
rownames(data) <- data$Specimen.ID

data <- data[, c("Specimen.ID", "Cruise", "Notochaetae.pairs", "Neurochaetea.pairs")]

data$Notochaetae.pairs <- as.numeric(data$Notochaetae.pairs)
data$Neurochaetea.pairs <- as.numeric(data$Neurochaetea.pairs)#


traits <- data[, c("Notochaetae.pairs", "Neurochaetea.pairs")]
traits_scaled <- scale(traits)
dist_matrix <- dist(traits_scaled)
hc <- hclust(dist_matrix, method = "ward.D2")
dend <- as.dendrogram(hc)
k <- 4
dend_colored <- color_branches(dend, k = k)
cruise_colors <- ifelse(data$Cruise == 1, "blue",
ifelse(data$Cruise == 2, "red", "black"))
labels_colors(dend_colored) <- cruise_colors[order.dendrogram(dend_colored)]

png("dendrogram.png", width = 1200, height = 800, res = 150)
plot(dend_colored,
main = paste("Specimen clustering\n", k, "color-coded groups"),
ylab = "Height")
legend("topright", legend = c("Cruise 1", "Cruise 2"),
fill = c("blue", "red"), title = "Cruise")
dev.off()