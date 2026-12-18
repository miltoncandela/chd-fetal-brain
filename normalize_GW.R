
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10.csv')


transform_column <- function(x, column_name){
     leaky_transformation <- function(){
          leaky_relu <- function(x, mu, alpha, beta){
               return(ifelse(x > mu, (x - mu) * beta, alpha * (x - mu)))}
          
          reverse_min_max <- function(x_prime){
               return(min(df$GW) + (max(df$GW) - min(df$GW)) * x_prime)}
          
          center <- ifelse(column_name %in% c('GI_L', 'GI_R', 'GI_Avg'),
                           reverse_min_max(0.43), reverse_min_max(0.4))
          
          model_before <- lm(df[df$GW < center, column_name] ~ df[df$GW < center, 'GW'])
          model_after <- lm(df[df$GW > center, column_name] ~ df[df$GW > center, 'GW'])
          
          # if (column_name %in% c('GI_L', 'GI_R', 'GI_Avg')){
          #      off <- min(df[(df$GW > (center - reverse_min_max(0.01))) &
          #                   (df$GW < (center + reverse_min_max(0.01))), column_name])
          # } else {
          #      off <- mean(df[(df$GW > (center - reverse_min_max(0.01))) &
          #                   (df$GW < (center + reverse_min_max(0.01))), column_name])
          # }
          
          off <- mean(df[(df$GW > center - 0.15) & (df$GW < center + 0.15), column_name])
          return(df[, column_name] / (leaky_relu(df$GW, mu = center,
                                                 alpha = model_before$coef[2],
                                                 beta = model_after$coef[2]) + off))
     }
     
     lineal_transformation <- function(){
          model <- lm(df[, column_name] ~ df$GW)
          return(df[, column_name] / (df$GW * model$coef[2] + model$coef[1]))
     }
     
     exponential_transformation <- function(){
          model <- lm(log(df[,column_name]) ~ df[,'GW'])
          return(df[,column_name] / (exp(model$coef[1] + model$coef[2] * df$GW)))
     }
     
     return(lineal_transformation())
     
     if (column_name %in% c('GI_L', 'GI_R', 'GI_Avg')){return(leaky_transformation())}
     if (column_name %in% c('VolIn_L', 'VolIn_R', 'VolIn_Avg')){return(lineal_transformation())}
     if (column_name %in% c('VolCP_L', 'VolCP_R', 'VolCP_Avg')){return(exponential_transformation())}
     if (column_name %in% c('Area_L', 'Area_R', 'Area_Avg')){return(exponential_transformation())}
     if (column_name %in% c('Depth_L', 'Depth_R', 'Depth_Avg')){return(leaky_transformation())}
     if (column_name %in% c('aMC_L', 'aMC_R', 'aMC_Avg')){return(exponential_transformation())}
}

for (column in colnames(df)){
     if (!(column %in% c('Subject', 'GW', 'Class'))){
          df[,column] <- transform_column(df[,column], column)
     }
}

write.csv(df, 'C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10_GW_norm.csv', row.names = FALSE)


df <- df[,-c(ncol(df) - 1, ncol(df) - 2)]
df[df$Class == 'Case', 'Class'] <- 'CHD'
data_x <- df[,-ncol(df)]


# # Lineal
# df[,'VolIn_Avg'] <- df[,'VolIn_Avg'] + 1
df[,'VolIn_Avg'] <- df$VolIn_Avg / 10^3

# png('VolIn_non.png')
plot(df$VolIn_Avg ~ df$GW, ylab = 'Inner Volume (Average) [cm^3]',
     xlab = 'Gestational Weeks (GW)',
     main = paste0('R = ', round(cor(df$VolIn_Avg, df$GW), 4)))
model <- lm(df$VolIn_Avg ~ df$GW)
lines(df$GW, df$GW * model$coef[2] + model$coef[1], col = 'red', lwd = 2)
legend('top', legend = c('Observation', 'Model'), bty = 'n',
       pch = c(1, -1), lty = c(0, 1), lwd = c(0, 2), col = c(1, 2))
# legend('right', legend = paste0(c('R = ', round(cor(df$VolIn_Avg, df$GW), 4))), bty = 'n', pch = -1)
dev.off()

png('VolIn_adj.png')
plot(df$VolIn_Avg / (df$GW * model$coef[2] + model$coef[1]) ~ df$GW,
     main = paste0('R = ', round(cor(df$VolIn_Avg / (df$GW * model$coef[2] + model$coef[1]), df$GW), 4)),
     xlab = 'Gestational Weeks (GW)', ylab = 'Adjusted Inner Volume (Average)')
legend('topleft', bty = 'n', pch = 1, legend = 'Observation')
dev.off()


# # Leaky ReLU
# df[,'GI_Avg'] <- df[,'GI_Avg'] + 1
leaky_relu <- function(x, mu, alpha, beta){return(ifelse(x > mu, (x - mu) * beta, alpha * (x - mu)))}
reverse_min_max <- function(x_prime){return(min(df$GW) + (max(df$GW) - min(df$GW)) * x_prime)}


png('GI_non.png')
plot(df[,'GI_Avg'] ~ df[,'GW'], ylab = 'Gyrification Index (Average)', xlab = 'Gestational Weeks (GW)',
     main = paste0('R = ', round(cor(df$GI_Avg, df$GW), 4)))
center = reverse_min_max(0.43)
model_before <- lm(df[df$GW < center, 'GI_Avg'] ~ df[df$GW < center, 'GW'])
model_after <- lm(df[df$GW > center, 'GI_Avg'] ~ df[df$GW > center, 'GW'])
off <- min(df[(df$GW > center - 0.15) & (df$GW < center + 0.15), 'GI_Avg'])
lines(df$GW[order(df$GW)], leaky_relu(df$GW[order(df$GW)], mu = center,
                                      alpha = model_before$coef[2],
                                      beta = model_after$coef[2]) + off,
      col = 'red', lwd = 2)
legend('top', legend = c('Observation', 'Model'), bty = 'n',
       pch = c(1, -1), lty = c(0, 1), lwd = c(0, 2), col = c(1, 2))
dev.off()

plot(df[, 'GI_Avg'] / (leaky_relu(df$GW, mu = center,
                                  alpha = model_before$coef[1],
                                  beta = model_after$coef[2]) + off) - 1 ~ df[, 'GW'])


df[,'Depth_Avg'] <- df[,'Depth_Avg'] + 1
leaky_relu <- function(x, mu, alpha, beta){return(ifelse(x > mu, (x - mu) * beta, alpha * (x - mu)))}

plot(df[,'Depth_Avg'] ~ df[,'GW'])
center = 0.4
model_before <- lm(df[df$GW < center, 'Depth_Avg'] - 1 ~ 0 + df[df$GW <= center, 'GW'])
model_after <- lm(df[df$GW > center, 'Depth_Avg'] ~ df[df$GW > center, 'GW'])
off <- mean(df[(df$GW > center - 0.01) & (df$GW < center + 0.01), 'Depth_Avg'])
points(df$GW, leaky_relu(df$GW, mu = center,
                         alpha = model_before$coef[1],
                         beta = model_after$coef[2]) + off,
       col = 'red')

plot(df[, 'Depth_Avg'] / (leaky_relu(df$GW, mu = center,
                                     alpha = model_before$coef[1],
                                     beta = model_after$coef[2]) + off) - 1 ~ df[, 'GW'])



df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_base.csv')

min_max <- function(x, feature){
     return((x - min(df[,feature])) / (max(df[,feature]) - min(df[,feature])))}

# # Exponential
df[,'VolCP_Avg'] <- df$VolCP_Avg / 10^3
# df[,'VolCP_Avg'] <- min_max(df$VolCP_Avg, 'VolCP_Avg') + 10
df[,'GW'] <- min_max(df$GW, 'GW')


# png('volcp_non2.png')
plot(df$VolCP_Avg ~ df$GW, ylab = 'Cortical Volume (Average) [cm^3]',
     xlab = 'Gestational Weeks (GW)',
     main = paste0('R = ', round(cor(df$VolCP_Avg, df$GW), 4)))
model <- lm(log(df[,'VolCP_Avg']) ~ df[,'GW'])
lines(df$GW[order(df$GW)], exp(model$coef[1] + model$coef[2] * df$GW[order(df$GW)]),
      col = 'red', lwd = 2)
legend('top', legend = c('Observation', 'Model'), bty = 'n',
       pch = c(1, -1), lty = c(0, 1), lwd = c(0, 2), col = c(1, 2))
dev.off()

plot((df[,'VolCP_Avg'] + 1) / (exp(model$coef[1] + model$coef[2] * df$GW) + 1 - 0.1) ~ df[,'GW'])

model <- lm(log(df[,'Area_Avg'] + 0.1) ~ df[,'GW'])
plot(df[,'Area_Avg'] + 1 ~ df[,'GW'])
points(df$GW, exp(model$coef[1] + model$coef[2] * df$GW) + 1 - 0.1, col = 'red')

plot((df[,'Area_Avg'] + 1) / (exp(model$coef[1] + model$coef[2] * df$GW) + 1 - 0.1) ~ df[,'GW'])


## Histogram of GW
library(lattice)

df$GW <- as.numeric(df$GW)
df$Class <- as.factor(df$Class)

histogram(~GW | Class, data = df, main = "Histogram of Two Groups",
          xlab = "GA", ylab = "Frequency", layout = c(1, 2))

with(df, boxplot(GW ~ Class, ylab = 'Gestational Week (GW)', xlab = ''))
t.test(GW ~ Class, data = df)

with(df, boxplot(Cube_VolCP_R.D.Inte_VolIn_RL ~ Class, ylab = 'Gestational Week (GW)', xlab = ''))
t.test(Cube_VolCP_R.D.Inte_VolIn_RL ~ Class, data = df)

with(df, boxplot(Inte_Area_LR.D.Quad_Area_Avg ~ Class, ylab = 'Gestational Week (GW)', xlab = ''))
t.test(Inte_Area_LR.D.Quad_Area_Avg ~ Class, data = df)

hist(df[df$Class == 'Case', 'GW'])
hist(df[df$Class == 'Control', 'GW'])

