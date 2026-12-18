
# Option 1
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10_GW_norm.csv')
df <- df[df$Class != 'Placenta', ]
data_x <- df[,-c(1, 2, 3)]

# Option 2
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_base.csv')
data_x <- df[,-c(1, 2, 3)]

# Perform PCA
pca_result <- prcomp(data_x, scale. = TRUE)

# Summary of PCA
summary(pca_result)

# Accessing principal components
principal_components <- pca_result$x
print("Principal Components:")
print(principal_components)

# Accessing proportion of variance explained by each principal component
proportion_variance <- pca_result$sdev^2 / sum(pca_result$sdev^2)
print("Proportion of Variance Explained:")
print(proportion_variance)

# Plotting scree plot
plot(pca_result)

# png('ml_chd/pca_variance.png')
# plot(cumsum(proportion_variance[1:10])*100, ylim = c(50, 100),
#      type = 'l', lwd = 2, ylab = 'Variance explained (%)', xlab = 'Number of components (n)')
# dev.off()

# png('ml_chd/pca_comp2.png')
plot(x = principal_components[,1], y = principal_components[,2], 
     col = as.factor(df$Class), xlab = paste0('PC1 (', round(proportion_variance[1]*100, 2), '%)'),
     ylab = paste0('PC2 (', round(proportion_variance[2] * 100, 2), ' %)'))
legend(legend = unique(as.factor(df$Class)), 'top', fill = 1:2, bty = 'n')
# dev.off()

png('ml_chd/pca_adj.png', width = 240)
stat_test <- wilcox.test(principal_components[,1] ~ Class, data = df)
with(df, boxplot(principal_components[,1] * 3 ~ Class, xlab = '', names = c('CHD', 'TD'),
                 ylab = paste0('PCA1 (', round(proportion_variance[1]*100, 2), '%)'),
                 main = paste0('Wilcoxon, p = 0.0001')))
text(1.5, 2.1, '***', cex = 3)
dev.off()

write.csv(principal_components, 'C:/Users/Milton/PycharmProjects/ml_chd/comp_pca_GW.csv')
