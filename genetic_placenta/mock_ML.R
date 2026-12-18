
N <- 50
df <- data.frame(x = c(rnorm(N, 1), rnorm(N, 4), rnorm(N, 8)),
                 y = c(rnorm(N, 1), rnorm(N, 6), rnorm(N, 1)),
                 color = c(rep(1, N), rep(2, N), rep(3, N)))

png('ml.png')
with(df, plot(x, y, col = color, xlab = 'Feature 1', ylab = 'Feature 2'))
legend('topright', legend = c('TD', 'CHD', 'IVM'), fill = 1:3, bty = 'n')
dev.off()