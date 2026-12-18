df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10.csv')

df <- df[order(df$Class), ]

class_vals <- as.factor(df$Class)
pch_values <- as.numeric(class_vals)

features <- c('VolIn_Avg', 'VolCP_Avg', 'Depth_Avg', 'Area_Avg', 'aMC_Avg', 'GI_Avg')
classess <- c('Case', 'Control', 'dHCP', 'Placenta')

for (i_feature in 1:length(features)){
     feature <- features[i_feature]
     png(paste0('all_slope_', feature, '.png'))
     plot(df[, feature] ~ df[,'GW'], col = class_vals, pch = pch_values, xlab = 'GW', ylab = feature)
     legend('topleft', legend = unique(as.factor(df$Class)), col = 1:4, pch = 1:4, bty = 'n')
     
     slopes <- c()
     bs <- c()
     for (i_class in 1:length(classess)){
          curr_df <- df[df$Class == classess[i_class],]
          model <- lm(curr_df[, feature] ~ curr_df[,'GW'])
          lines(df$GW, df$GW * model$coef[2] + model$coef[1], col = i_class, lwd = 1)
          slopes <- c(slopes, round(model$coef[2], 2))
          bs <- c(bs, round(model$coef[1], 2))
          print(paste(classess[i_class], model$coef[2], model$coef[1]))
     }
     legend('bottom', legend = paste0('m = ', slopes), col = 1:4, lty = 1, bty = 'n')
     legend('bottomright', legend = paste0('b = ', bs), col = 1:4, lty = 1, bty = 'n')
     dev.off()
}

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10.csv')
df <- df[order(df$Class), ]

class_vals <- as.factor(df$Class)
pch_values <- as.numeric(class_vals)

png('same.png')
with(df, plot(VolCP_Avg ~ VolIn_Avg, col = as.factor(Class), pch = pch_values))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')
dev.off()

png('non_same.png')
with(df, plot(VolCP_Avg ~ Depth_Avg, col = as.factor(Class), pch = pch_values))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')
dev.off()

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10_GW_norm.csv')
df <- df[order(df$Class), ]

class_vals <- as.factor(df$Class)
pch_values <- as.numeric(class_vals)

png('same_adj.png')
with(df, plot(VolCP_Avg ~ VolIn_Avg, col = as.factor(Class), pch = pch_values, ylim = c(0.75, 1.3), xlim = c(0.8, 1.2)))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')
dev.off()

png('non_same_adj.png')
with(df, plot(VolCP_Avg ~ Depth_Avg, col = as.factor(Class), pch = pch_values, ylim = c(0.75, 1.3), xlim = c(0.8, 1.2)))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')
dev.off()


