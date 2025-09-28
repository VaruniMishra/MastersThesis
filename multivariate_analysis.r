install.packages(c("ggplot2", "factoextra"))
library(ggplot2)
library(factoextra)
library(cluster)

data <- read.csv("Laetmonice multivariate.csv")

colnames(data) <- c("SpecimenID", "BodyLength", "BodyWidth",
                    "ElytraPairs", "NotochaetePairs", "NeurochaetePairs")

data_numeric <- data[, c("BodyLength", "BodyWidth",
"ElytraPairs", "NotochaetePairs", "NeurochaetePairs")]

set.seed(123)

km <- kmeans(data_numeric, centers = 3, nstart = 25)
data$Cluster <- as.factor(km$cluster)
# PCA
pca <- prcomp(data_numeric, scale. = TRUE)
# Variable contributions
pca_vars <- get_pca_var(pca)
var_contrib_total <- rowSums(pca_vars$contrib[, 1:2])
# Top 5 contributing variables
top_vars <- names(sort(var_contrib_total, decreasing = TRUE)[1:5])
top_var_coord <- pca_vars$coord[top_vars, ]
# Convert to data frame for arrows
arrow_df <- as.data.frame(top_var_coord)
arrow_df$Variable <- rownames(arrow_df)
arrow_colors <- RColorBrewer::brewer.pal(5, "Set1")  # 5 distinct colors
# Scaling factor for arrows
arrow_scale <- 3

# PCA plot of specimens
p <- fviz_pca_ind(pca,
geom = "point",
col.ind = data$Cluster,          # specimen clusters
palette = c("#E64B35", "#4DBBD5", "#00A087"),
pointshape = 19,
repel = TRUE) +
ggtitle("PCA: Specimens + Top 5 Variable Contributions") +
theme_minimal(base_size = 12) +
geom_segment(data = arrow_df,
               aes(x = 0, y = 0, xend = Dim.1 * arrow_scale, yend = Dim.2 * arrow_scale),
             color = "black",
               arrow = arrow(length = unit(0.3,"cm")),
               size = 1, alpha = 0.8) +
geom_text(data = arrow_df,
          aes(x = Dim.1 * arrow_scale *1.1, y = Dim.2 * arrow_scale * 1.1),
          label = rownames(top_var_coord))+
guides(color = guide_legend(title = "Col."))

png("pca_plot.png", width=1200, height=800, res=150)
print(p)
dev.off()

