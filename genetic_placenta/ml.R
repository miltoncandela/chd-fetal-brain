df <- read.csv('ml_chd/data.csv')

print(df)

barplot(tapply(df$VolCP_L, df$Condition, mean))

df[,'Condition'] <-factor(df$Condition, levels = c('Placenta', 'CHD'))

plot(df[,'GI_L']/df[,'VolIn_L'], df[,'VolCP_R']/df[,'Area_L'],
     col = df$Condition, pch = 1, cex = 1.5,
     xlab = 'GI_L / VolIn_L', ylab = 'VolCP_R / Area_L')
legend('topright', pch = 1, col = c(2, 1), legend = c('CHD', 'TD'), bty = 'n',
       pt.cex = 2, cex = 1.5)


# Sigmoid function
c <- 2
data <- seq(-10, 10, 0.1)

plot(data, 1/(1 + exp(-data/c)), xlab = 'x2', ylab = 'sigmoid(x2)')

