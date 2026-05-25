#Investigating UCI floral data with ML techniques

iris.uci <- read.csv(
  url("http://archive.ics.uci.edu/ml/machine-learning-databases/iris/iris.data"),
  header = FALSE)
colnames(iris.uci) <- c("sepal.length","sepal.width","petal.length","petal.width","species")

iris.uci[35,4] <- 0.2
iris.uci[38,2:3] <- c(3.6, 1.4)

library(plyr)
iris.uci$species <- mapvalues(iris.uci$species,
                              from = c("Iris-setosa","Iris-versicolor","Iris-virginica"),
                              to   = c("setosa","versicolor","virginica"))

#Data summary
head(iris.uci)
summary(iris.uci)

#GGally plot
library(GGally)
ggpairs(iris.uci, aes(color = species, fill = species))

#Histograms & graphics 
dev.off()                              
windows()                             
par(mfcol = c(2,2), mar = c(4,4,2,1))
for(i in 1:4){
  hist(iris.uci[,i],
       xlab = colnames(iris.uci)[i],
       cex.lab = 1.2,
       main = "")
}

#Pairs plot
windows()
par(mar = c(4,4,2,1))
pairs(iris.uci[,1:4],        
      lower.panel = NULL, cex = 2, pch = 21, cex.labels = 2,
      bg = c("black","grey","white")[as.factor(iris.uci$species)])
par(xpd = NA)
legend("bottomleft", inset = c(-.5,0),
       legend = levels(as.factor(iris.uci$species)),
       pch = 21, pt.bg = c("black","grey","white"), pt.cex = 2,
       y.intersp = .2, cex = 1.5, bty = "n")

#Legend
#Margin for legend
windows()
par(mar = c(4,4,2,1), oma = c(4,6,0,0)) 
pairs(iris.uci[,1:4],
      lower.panel = NULL, cex = 2, pch = 21, cex.labels = 2,
      bg = c("black","grey","white")[as.factor(iris.uci$species)])
par(xpd = NA)
legend(x = -0.3, y = 0.15,                         
       legend = levels(as.factor(iris.uci$species)),
       pch = 21,
       pt.bg = c("black","grey","white"),
       pt.cex = 2,
       cex = 1.2,
       bty = "n",
       title = "Species")

#Plot matrix creation
library(ggplot2)
ggpairs(iris.uci, aes(color = species))

#Plot matrix in grey
plot.matrix <-ggpairs(iris.uci,aes(color= species))

for(i in 1:5) {
  for(j in 1:5){
    plot.matrix[i,j] <- plot.matrix[i,j] +
      scale_color_grey() +
      scale_fill_grey()
  }
}

plot.matrix


## Clustering

# K-means 
km <- kmeans(iris.uci[,1:4], centers = 3)

# Plot 
windows()
plot(iris.uci[,1:2], 
     col = km$cluster,
     pch = 21, 
     bg = c("black","grey","white")[km$cluster],
     main = "K-means Clustering")
points(km$centers[,1:2], pch = 8, cex = 2, lwd = 2)
legend("topright",
       legend = c("Cluster 1","Cluster 2","Cluster 3"),
       pch = 21,
       pt.bg = c("black","grey","white"),
       pt.cex = 2,
       bty = "n")


# Add cluster centers
points(km$centers[,1:2], pch = 8, cex = 2, lwd = 2)

install.packages("factoextra")
library(factoextra)

# K-means plot
fviz_cluster(km, data = iris.uci[,1:4])




# Hierarchical clustering 
hc <- hclust(dist(iris.uci[,1:4]))

# Plot dendrogram
windows()
plot(hc, 
     labels = iris.uci$species,  # label by species
     cex = 0.5,                  # smaller text
     main = "Hierarchical Clustering Dendrogram",
     xlab = "", sub = "")

# Draw boxes around the 3 clusters
rect.hclust(hc, k = 3, border = c("black","grey","red"))

# Dendrogram
fviz_dend(hc, k = 3, cex = 0.5)

