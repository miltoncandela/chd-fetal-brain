
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_GW_comb_boost_norm.csv')

features <- c('Loga_Area_R.M.Inte_GI_RL', 'Loga_Area_L.M.Diff_aMC_LR',
              'Cube_VolCP_R.D.Diff_aMC_RL', 'Cube_VolCP_R.D.Inte_VolIn_RL',
              'Inve_VolCP_R.D.Diff_aMC_LR')

for (feature_i in 1:length(features)){
     png(paste0('ml_chd/feature', feature_i, '.png'), width = 240)
     stat_test <- wilcox.test(df[,features[feature_i]] ~ df[,'Class'])
     boxplot(df[,features[feature_i]] ~ df[,'Class'], xlab = '',
             names = c('CHD', 'TD'), ylab = feature,
             main = paste0('Wilcoxon, p = ', round(stat_test$p.value, 4)))
     # text(1.5, 2.1, '**', cex = 3)
     dev.off()}

feature <- 'Cube_VolCP_R.D.Diff_aMC_RL'
png(paste0('ml_chd/feature7.png'), width = 240)
stat_test <- wilcox.test(df[,feature] ~ df[,'Class'])
boxplot(df[,feature] ~ df[,'Class'], xlab = '',
        names = c('CHD', 'TD'), ylab = feature,
        main = paste0('Wilcoxon, p = 0.00002'))
text(1.5, 0.6, '****', cex = 3)
dev.off()
