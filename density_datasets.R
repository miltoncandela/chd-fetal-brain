
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_GW_comb_boost_norm.csv')


# Inve_VolCP_R-D-Diff_aMC_LR
feature <- 'Inve_VolCP_R.D.Diff_aMC_LR'

plot(density(df[df$Class == 'Case', feature]), col = 'red', lwd = 5, ylim = c(0, 4.5))
lines(density(df[df$Class == 'Control', feature]), col = 'grey', lwd = 5)
legend('right', c('CHD', 'Control'), lwd = 5, col = c('red', 'grey'))

# ,
# xlim = c(-1, 12), main = '', col = 'lightgreen', lwd =5, xlab = '# Attempts')
lines(density(df[(df$Meeting==2) & (df$Status == 'Failed'), 'Attempts']), col = 'grey', lwd = 5)
legend('topright', c('Processed', 'Failed'), lwd = 5, col = c('lightgreen', 'grey'), bty = 'n')


plot(density(df[(df$Meeting==2) & (df$Status == 'Processed'), 'Attempts']),
     xlim = c(-1, 12), main = '', col = 'lightgreen', lwd =5, xlab = '# Attempts')
lines(density(df[(df$Meeting==2) & (df$Status == 'Failed'), 'Attempts']), col = 'grey', lwd = 5)
legend('topright', c('Processed', 'Failed'), lwd = 5, col = c('lightgreen', 'grey'), bty = 'n')
