# PCA---R

 data.matrix <- matrix(nrow=100, ncol=10)
  colnames(data.matrix) <- c(
    paste("normal", 1:5, sep=""),
    paste("ubnormal", 1:5, sep=""))
  rownames(data.matrix) <- paste("gene", 1:100, sep="")
  
  head(data.matrix)
  
  for (i in 1:100) {
    normal.values <- rpois(5, lambda=sample(x=10:1000, size=1))
    ubnormal.values <- rpois(5, lambda=sample(x=10:1000, size=1))
    
    data.matrix[i,] <- c(normal.values, ubnormal.values)
  }
  head(data.matrix)
  
  dim(data.matrix)
  
  My_pca <- prcomp(t(data.matrix), scale=TRUE)
  
  plot(pca$x[,1], pca$x[,2])
  
  
  pca.var <- pca$sdev^2
  pca.var.per <- round(pca.var/sum(pca.var)*100, 1)
  
  barplot(pca.var.per, main="Scree Plot", xlab="Principal Component", 
          ylab="Percent Variation")

 
## now make a fancy looking plot that shows the PCs and the variation:
library(ggplot2)
 
pca.data <- data.frame(Sample=rownames(pca$x),
  X=pca$x[,1],
  Y=pca$x[,2])
pca.data
 
ggplot(data=pca.data, aes(x=X, y=Y, label=Sample)) +
  geom_text() +
  xlab(paste("PC1 - ", pca.var.per[1], "%", sep="")) +
  ylab(paste("PC2 - ", pca.var.per[2], "%", sep="")) +
  theme_bw() +
  ggtitle("My PCA Graph")
 
## get the name of the top 10 measurements (genes) that contribute
## most to pc1.
loading_scores <- pca$rotation[,1]
