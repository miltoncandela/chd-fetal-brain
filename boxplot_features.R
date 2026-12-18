library(lattice)

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10.csv')

# png('histGW_7.png')
with(df, histogram(~GW | Class, layout = c(1, 4),
                   # breaks = c(26, 28, 30, 32, 34, 36, 38)))
                   breaks = c(22, 24, 26, 28, 30, 32, 34, 36, 38)))
# dev.off()

with(df, histogram(~GW | Class, layout = c(1, 4)))

png('histGW_10.png')
with(df, histogram(~GW | Class, layout = c(1, 4), breaks = c(28, 29, 30, 31, 32, 33, 34)))
dev.off()

png('boxGW_10.png', width = 240)
with(df, boxplot(GW ~ Class, las = 2, xlab = ''))
dev.off()

## Other

with(df[df$Class != 'Case',], t.test(GW ~ Class))$p.value
with(df[(df$Class != 'Case') & (df$Class != 'Control'),], t.test(GW ~ Class))$p.value
with(df[(df$Class != 'Case') & (df$Class != 'Placenta'),], t.test(GW ~ Class))$p.value
with(df[(df$Class != 'Case') & (df$Class != 'dHCP'),], t.test(GW ~ Class))$p.value
with(df[(df$Class != 'Case') & (df$Class != 'Control'),], t.test(GW ~ Class))$p.value



with(df[df$Class != 'Case',], t.test(GW ~ Class))$p.value
with(df[df$Class != 'Control',], t.test(GW ~ Class))$p.value
with(df[df$Class != 'dHCP',], t.test(GW ~ Class))$p.value

with(df, histogram(~GW | Class, layout = c(1, 3)))
plot(density(df[df$Class == 'Case', 'GW']), col = 'red', lwd = 5)
lines(density(df[df$Class == 'Control', 'GW']), col = 'blue', lwd = 5)
lines(density(df[df$Class == 'dHCP', 'GW']), col = 'grey', lwd = 5)

legend('right', c('CHD', 'Control'), lwd = 5, col = c('red', 'grey'))

png('histVolIn_7.png', width = 240)
with(df, boxplot(VolIn_Avg ~ Class))
dev.off()

png('histVolCP_7.png', width = 240)
with(df, boxplot(VolCP_Avg ~ Class))
dev.off()

png('histArea_7.png', width = 240)
with(df, boxplot(Area_Avg ~ Class))
dev.off()

with(df, boxplot(VolCP_Avg ~ Class))

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dC5_GW_norm.csv')
with(df, boxplot(VolIn_Avg ~ Class))
with(df, boxplot(VolCP_Avg ~ Class))

with(df[df$Class != 'Case',], t.test(VolIn_Avg ~ Class))$p.value
with(df[df$Class != 'Control',], t.test(VolIn_Avg ~ Class))$p.value
with(df[df$Class != 'dHCP',], t.test(VolIn_Avg ~ Class))$p.value

with(df[df$Class != 'Case',], t.test(VolCP_Avg ~ Class))$p.value
with(df[df$Class != 'Control',], t.test(VolCP_Avg ~ Class))$p.value
with(df[df$Class != 'dHCP',], t.test(VolCP_Avg ~ Class))$p.value


cor(df[df$Class == 'Placenta', 'VolCP_Avg'], df[df$Class == 'Case', 'VolCP_Avg'])

