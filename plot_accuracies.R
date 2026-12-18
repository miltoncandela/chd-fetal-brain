df <- read.csv(paste0('C:/Users/Milton/PycharmProjects/ml_chd/accuracy_results_dPC10_RF_skf10.csv'))
df_info <- df[df$Fold == 0, c(1, 2, 3, 4)]
df2 <- df[df$Fold == 0, -c(1, 2, 3, 4)]

for (n_fold in c(1, 2, 3, 4, 5, 6, 7, 8, 9)){
     curr_df <- df[df$Fold == n_fold, -c(1, 2, 3, 4)]
     df2 <- df2 + curr_df
     
}
df2 <- df2 / 10
df2 <- cbind(df_info, df2)

# df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/accuracy_div_results_dPC10_RF5.csv')

df_sub <- df2[df2$Metric == 'accuracy',]
selected_model = 'ET'


# png('ml_chd/dt_dPCdiv.png')
plot(-1, -1, xlim = c(2, 48), xlab = 'Number of features',
     # ylim = c(0.775, 0.925)
     # ylim = c(0.7, summary(df_sub[,selected_model])[6] + 0.02),
     ylim = c(summary(df_sub[,selected_model])[1], summary(df_sub[,selected_model])[6] + 0.05),
     ylab = 'Accuracy (%)', main = 'DT')
types_data <- unique(df2$Data)
for (data_i in 1:length(types_data)){
     curr_df = df_sub[df_sub$Data == types_data[data_i],]
     lines(curr_df[,selected_model] ~ curr_df[,'Features'], col = data_i, lwd = 2)
}
#legend('topleft', legend = c('Combined adjusted (20,453) [RRFI]', 'Combined adjusted (20,453)',
#                             'Non-linear adjusted (118)', 'Base adjusted (18)', 'Base (18)'), lwd = 2, col = 1:5, bty = 'n')

legend('topleft', legend = c('Base (18)', 'Base adjusted (18)',
                         'Non-linear adjusted (118)'), lwd = 2, col = 1:3, bty = 'n')
legend('topright', legend = c('Combined adjusted (20,453)',
                             'Combined adjusted (20,453) [RRFI]'), lwd = 2, col = 4:5, bty = 'n')
# dev.off()
