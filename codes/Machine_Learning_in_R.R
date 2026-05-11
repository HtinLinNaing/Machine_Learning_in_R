####### 1 #######
set.seed(543)

library(data.table)
#fread automatically detects the separator and header
df <- fread("./data/data_multiple_linear_regression.txt")
head(df)

new_df <- df[,-1]
head(new_df)

df_standard <- as.data.frame(new_df)
head(df_standard)

#multi regression model
multi_regression_model <- lm(dependent ~ predictor1 + predictor2 + predictor3, data = df_standard)

summary(multi_regression_model)
#need to drop predator2, p-value is 0.867 > 0.05, making noise to the model

#improved model without the non-significant variable
improved_model <- lm(dependent ~ predictor1 + predictor3, data = df_standard)
summary(improved_model)

####used method = the Ordinary Least Squares (OLS) estimation method (which is one of linear model)
####improvement = Full Model to a Reduced Model to cancel nosie
####other possible method = Ridge (shrinks coefficients towards zero but keeps all variables),
####                        Logistic Regression (for binary, yes/no, 1/0)
####other possible models = Polynomial Regression (For Non-Linearity)
####                        Random Forest (Machine Learning Approach)


#Multicollinearity (high R square with no signisificant predator =
#predictors are too highly correlated with each other)
library(car)
vif(multi_regression_model)
##they have coorelation but nearly no correlation the value are near 1

#interaction, does variable are associated each other
interaction_model <- lm(dependent ~ predictor1 * predictor3, data = df_standard)
summary(interaction_model)
##they have a little change on p value but not significantly 

#############################################################

###### 2 ######
df_2 <- fread("./data/data_clustering.txt")
head(df_2)

df_2_standard <- as.data.frame(df_2)
head(df_2_standard)

library(ggplot2)
ggplot(scaled, aes(xu, yu)) + geom_point(size = 2)

scaled <- scale(df_2_standard[,2:3])
head(scaled)

#clustering the data into 2,3,4,5 clusters
data_2_cluster <- sapply(2:5, function(k){ 
  kmeans(scaled, centers = k, nstart = 20)$cluster 
})

#create a data frame and name columns
cluster_df <- as.data.frame(data_2_cluster)
colnames(cluster_df) <- paste0("Cluster", 2:5)
head(cluster_df)

#combine original data with cluster columns
final_df <- cbind(df_2_standard, cluster_df)
head(final_df)


#extra
#check which cluster is the best to choose
#calculate total within-cluster sum of squares for each k
wss <- sapply(2:5, function(k){
  kmeans(scaled, centers = k, nstart = 20)$tot.withinss
})

#elbow method plot
plot(2:5, wss, type="b", pch=19, frame=FALSE, 
     xlab="Number of clusters K",
     ylab="Total within-clusters sum of squares")
#### cluster with k = 3 is the best cluster according to elbow method

#save the four plots as .pdf file
pdf("./results/cluster_four_plots.pdf", width = 8, height = 8)

#set the plot window to show 2 rows and 2 columns
par(mfrow = c(2, 2))

#loop the cluster columns
for (i in 4:7) {
  plot(final_df$xu, final_df$yu, 
       col = final_df[, i], 
       pch = 19, 
       main = colnames(final_df)[i],
       xlab = "xu", ylab = "yu")
}

#reset the plot window
par(mfrow = c(1, 1))

dev.off()

#save the data frame as .txt file
write.table(final_df, "./results/clustering.txt", sep = "\t", row.names = FALSE, quote = FALSE)


#### Clustering = Unsupervised Machine Learning
#### used clustering method = k_means Clustering
#### alternative ways = Hierarchical Clustering, Gaussian Mixture Models