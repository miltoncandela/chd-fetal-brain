
library(GA)
library(class)

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dC2_GW_comb_boost_norm.csv')

summary(df$GW)
t.test(df[df$Class == 'Case', 'GW'], df[df$Class == 'Control', 'GW'])
png('distribution_CHD_dHCP.png', width = 240)
with(df, boxplot(GW ~ Class, xlab = '', names = c('CHD (case)', 'dHCP')))
dev.off()

df <- df[,-c(ncol(df) - 1, ncol(df) - 2)]
# df <- df[,-c(ncol(df) - 2)]

decode_class <- function(x){
     if (substr(x, 1, 3) == 'FCB'){
          return ('CHD')
     } else {return('dHCP')}
}
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dC5_GW_norm.csv')
df['Class2'] <- sapply(df$Subject, decode_classe_class)

with(df, plot(VolCP_R ~ Area_R, col = as.factor(Class2)))
legend('topleft', legend = unique(as.factor(df$Class2)), col = 1:2, pch = 1, bty = 'n')

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dC8_GW_norm.csv')
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC10_GW_norm.csv')
df <- df[order(df$Class), ]

class_vals <- as.factor(df$Class)
pch_values <- as.numeric(class_vals)

with(df, plot(VolCP_Avg ~ Depth_Avg, col = as.factor(Class), pch = pch_values))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')

with(df, plot(VolCP_Avg ~ Area_Avg, col = as.factor(Class), pch = pch_values,
              xlim = c(0.8, 1.2), ylim = c(0.6, 1.4)))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')

with(df, plot(GI_Avg ~ Depth_Avg, col = as.factor(Class), pch = pch_values,
              xlim = c(0.8, 1.2), ylim = c(0.9, 1.1)))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')

with(df, plot(VolCP_Avg ~ VolIn_Avg, col = as.factor(Class), pch = pch_values))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC_GW_norm.csv')
df <- df[order(df$Class), ]

feature <- 'Area_Avg'

plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 0.0001))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')

library(ggpubr)
df2 <- df[(df$Area_Avg > 0.8) & (df$Area_Avg < 1.2) & (df$VolCP_Avg > 0.6) & (df$VolCP_Avg < 1.4),]
ggscatterhist(df2, x = 'Area_Avg', y = 'VolCP_Avg', color = 'Class', size = 3, alpha = 0.6,
              palette = c(1, 2, 3, 4), margin.params = list(fill = 'Class', color = 'black', size = 0.2))

library(ggridges)
ggplot(df2, aes(x = VolCP_Avg, y = Class)) + geom_density_ridges(aes(fill = Class)) + scale_fill_manual(values = c(1, 2, 3, 4))

df2 <- df[(df$VolIn_Avg > 0.8),]
ggscatterhist(df2, x = 'VolIn_Avg', y = 'VolCP_Avg', color = 'Class', size = 3, alpha = 0.6,
              palette = c(1, 2, 3, 4), margin.params = list(fill = 'Class', color = 'black', size = 0.2))

df2 <- df[(df$GI_Avg > 0.8) & (df$GI_Avg < 1.2) & (df$Depth_Avg > 0.9) & (df$Depth_Avg < 1.1),]
ggscatterhist(df2, x = 'GI_Avg', y = 'Depth_Avg', color = 'Class', size = 3, alpha = 0.6,
              palette = c(1, 2, 3, 4), margin.params = list(fill = 'Class', color = 'black', size = 0.2))

with(df, plot(GI_Avg ~ Depth_Avg, col = as.factor(Class), pch = pch_values,
              xlim = c(0.8, 1.2), ylim = c(0.9, 1.1)))
legend('topleft', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), pch = c(1,2,3,4), bty = 'n')


# GA-adjusted density plots
df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dPC9_GW_norm.csv')
df <- df[order(df$Class), ]

class_vals <- as.factor(df$Class)
pch_values <- as.numeric(class_vals)

feature <- 'Area_Avg'
png('Area_Avg_dens.png')
plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 5))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')
dev.off()

feature <- 'aMC_Avg'
png(paste0(feature, '_dens.png'))
plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 5))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')
dev.off()

feature <- 'GI_Avg'
png(paste0(feature, '_dens.png'))
plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 12))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')
dev.off()

feature <- 'Depth_Avg'
png(paste0(feature, '_dens.png'))
plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 5))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')
dev.off()

feature <- 'VolCP_Avg'
png(paste0(feature, '_dens.png'))
plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 5))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')
dev.off()

feature <- 'VolIn_Avg'
png(paste0(feature, '_dens.png'))
plot(density(df[df$Class == 'Case', feature]), main = '', col = 1, lwd = 5,
     xlab = feature, ylim = c(0, 5))
lines(density(df[df$Class == 'Control', feature]), col = 2, lwd = 5)
lines(density(df[df$Class == 'dHCP', feature]), col = 3, lwd = 5)
lines(density(df[df$Class == 'Placenta', feature]), col = 4, lwd = 5)
legend('topright', legend = unique(as.factor(df$Class)), col = c(1,2,3,4), lty = 1, lwd = 5, bty = 'n')
dev.off()

png('volCP_avg_hist.png')
with(df, histogram(~VolCP_Avg | Class, layout = c(1, 4)))
dev.off()

png('aMC_avg_hist.png')
with(df, histogram(~aMC_Avg | Class, layout = c(1, 4)))
dev.off()

png('Depth_avg_hist.png')
with(df, histogram(~Depth_Avg | Class, layout = c(1, 4)))
dev.off()

png('Area_avg_hist.png')
with(df, histogram(~Area_Avg | Class, layout = c(1, 4)))
dev.off()

png('GI_avg_hist.png')
with(df, histogram(~GI_Avg | Class, layout = c(1, 4)))
dev.off()

png('volIn_avg_hist.png')
with(df, histogram(~VolIn_Avg | Class, layout = c(1, 4)))
dev.off()

with(df, histogram(~VolCP_Avg | Class, layout = c(1, 4)))
with(df, histogram(~VolCP_Avg | Class, layout = c(1, 4)))
with(df, histogram(~VolIn_Avg | Class, layout = c(1, 4)))
with(df, histogram(~VolCP_Avg | Class, layout = c(1, 4)))



legend('topright', c('Processed', 'Failed'), lwd = 5, col = c('lightgreen', 'grey'), bty = 'n')


plot(density(df[(df$Meeting==2) & (df$Status == 'Processed'), 'Attempts']),
     xlim = c(-1, 12), main = '', col = 'lightgreen', lwd =5, xlab = '# Attempts')
lines(density(df[(df$Meeting==2) & (df$Status == 'Failed'), 'Attempts']), col = 'grey', lwd = 5)
legend('topright', c('Processed', 'Failed'), lwd = 5, col = c('lightgreen', 'grey'), bty = 'n')



legend('topleft', legend = unique(as.factor(df$Class)), col = 1:4, pch = 1, bty = 'n')


png('amc_figdC7.png')
class_vals <- as.factor(df$Class)
pch_values <- as.numeric(class_vals)

#with(df, plot(VolCP_R ~ Area_R, col = as.factor(Class), pch = pch_values))
#with(df, plot(VolCP_R ~ GW, col = as.factor(Class), pch = pch_values))
#with(df, plot(Area_R ~ GW, col = as.factor(Class), pch = pch_values))
#with(df, plot(VolIn_R ~ GW, col = as.factor(Class), pch = pch_values))
with(df, plot(aMC_R ~ GW, col = as.factor(Class), pch = pch_values))

cor(df[df$Class == 'Control', 'VolCP_R'], df[df$Class == 'dHCP', 'VolCP_R'])
cor(df[df$Class == 'Control', 'Area_R'], df[df$Class == 'dHCP', 'Area_R'])
cor(df[df$Class == 'Control', 'VolIn_R'], df[df$Class == 'dHCP', 'VolIn_R'])
cor(df[df$Class == 'Control', 'VolCP_R'], df[df$Class == 'dHCP', 'VolCP_R'])

cor(df[df$Class == 'Control', 'VolCP_R'], df[df$Class == 'Case', 'VolCP_R'])
cor(df[df$Class == 'Control', 'Area_R'], df[df$Class == 'Case', 'Area_R'])
cor(df[df$Class == 'Control', 'VolIn_R'], df[df$Class == 'Case', 'VolIn_R'])
cor(df[df$Class == 'Control', 'VolCP_R'], df[df$Class == 'Case', 'VolCP_R'])

cor(df[df$Class == 'Case', 'VolCP_R'], df[df$Class == 'dHCP', 'VolCP_R'])
cor(df[df$Class == 'Case', 'Area_R'], df[df$Class == 'dHCP', 'Area_R'])
cor(df[df$Class == 'Case', 'VolIn_R'], df[df$Class == 'dHCP', 'VolIn_R'])
cor(df[df$Class == 'Case', 'VolCP_R'], df[df$Class == 'dHCP', 'VolCP_R'])


classes <- c('dHCP', 'Case', 'Control')
features <- c('VolCP_Avg', 'Area_Avg', 'VolIn_Avg', 'aMC_Avg', 'GI_Avg')

for (i_class in 1:length(classes)){
     m <- matrix(ncol = 3, nrow = 5)
     for (i_feature in 1:length(features)){
          for (j_class in 1:length(classes)){
               # print(paste(i_feature, j_class))
               m[i_feature, j_class] <- cor(df[df$Class == classes[i_class], features[i_feature]],
                                            df[df$Class == classes[j_class], features[i_feature]])
          }
     }
     m <- t(m)
     colnames(m) <- features
     rownames(m) <- classes
     
     png(paste0('heat', classes[i_class], '.png'))
     l <- levelplot(m, ylab = 'Features', xlab = 'Classes', main = paste('Correlation matrix',classes[i_class]))
     print(l)
     dev.off()
}

cor(df[df$Class == 'Control', 'VolCP_Avg'], df[df$Class == 'dHCP', 'VolCP_Avg'])
cor(df[df$Class == 'Control', 'Area_Avg'], df[df$Class == 'dHCP', 'Area_Avg'])
cor(df[df$Class == 'Control', 'VolIn_Avg'], df[df$Class == 'dHCP', 'VolIn_Avg'])
cor(df[df$Class == 'Control', 'VolCP_Avg'], df[df$Class == 'dHCP', 'VolCP_Avg'])

cor(df[df$Class == 'Control', 'VolCP_Avg'], df[df$Class == 'Case', 'VolCP_Avg'])
cor(df[df$Class == 'Control', 'Area_Avg'], df[df$Class == 'Case', 'Area_Avg'])
cor(df[df$Class == 'Control', 'VolIn_Avg'], df[df$Class == 'Case', 'VolIn_Avg'])
cor(df[df$Class == 'Control', 'VolCP_Avg'], df[df$Class == 'Case', 'VolCP_Avg'])

cor(df[df$Class == 'Case', 'VolCP_Avg'], df[df$Class == 'dHCP', 'VolCP_Avg'])
cor(df[df$Class == 'Case', 'Area_Avg'], df[df$Class == 'dHCP', 'Area_Avg'])
cor(df[df$Class == 'Case', 'VolIn_Avg'], df[df$Class == 'dHCP', 'VolIn_Avg'])
cor(df[df$Class == 'Case', 'VolCP_Avg'], df[df$Class == 'dHCP', 'VolCP_Avg'])

with(df, levelplot(VolCP_Avg ~ Class))



legend('topleft', legend = unique(as.factor(df$Class)), col = c(2, 3, 1), pch = c(2, 3, 1), bty = 'n')
dev.off()

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_dC5_GW_comb_boost_norm.csv')
with(df, plot(Inta_VolCP_R.D.Cube_aMC_Avg ~ Inve_Area_L.M.Inta_VolCP_R, col = as.factor(Class)))
legend('topleft', legend = unique(as.factor(df$Class)), col = 1:2, pch = 1, bty = 'n')

png('best_feature22.png', width = 240)
stat_test <- wilcox.test(Area_Avg ~ Class, data = df)
stat_test
with(df, boxplot(Inta_VolCP_R ~ Class, xlab = '', names = c('CHD', 'TD'),
                 ylab = 'Best Feature',
                 main = paste0('Wilcoxon, p = 0.0000000000006044')))
# text(1.5, 2.1, '***', cex = 3)
dev.off()

png('fig2_dC5.png')
with(df, plot(Inta_VolCP_R.D.Area_R ~ Inta_VolCP_R.D.Cube_aMC_Avg, col = as.factor(Class)))
legend('topleft', legend = unique(as.factor(df$Class)), col = 1:2, pch = 1, bty = 'n')
dev.off()

with(df, plot(Inta_VolCP_R.D.Area_R ~ Inta_VolCP_R.D.Cube_aMC_Avg, col = as.factor(Class)))

stat_test <- wilcox.test(Inta_VolCP_R ~ Class, data = df)
with(df, boxplot(Inta_VolCP_R.D.Area_R ~ Class, xlab = '', names = c('CHD', 'TD'),
                 ylab = 'Best Feature',
                 main = paste0('Wilcoxon, p = ', round(stat_test$p.value, 5))))
text(1.5, 2.1, '***', cex = 3)



with(df, plot(Inta_VolCP_L.M.Cube_VolIn_Avg ~ Inte_VolCP_LR.M.Quad_VolIn_Avg,
              col = as.factor(Class)))


with(df, plot(CubeVolCP.D.DiffGI ~ VolCP_R.D.DiffaMC, col = as.factor(Class)))

with(df, plot(Depth_R.M.ADiffVolCP ~ Depth_L.M.ADiffVolCP, col = as.factor(Class)))

with(df, plot(aMC_L ~ GI_R, col = as.factor(Class), xlim = c(0.2, 1)))

with(df, plot(CubeVolCP.D.DiffaMC ~ IntraVolIn.M.InteraMC, col = as.factor(Class)))

with(df, plot(CubeVolCP.D.DiffaMC ~ GI_L.D.GI_R, col = as.factor(Class)))


# Best
with(df, plot(GI_L.D.SDiffVolIn ~ InveArea.D.InterGI, col = as.factor(Class)))

with(df, plot(InveArea.M.InteraMC ~ InveVolCP.M.InteraMC, col = as.factor(Class),
              xlim = c(0, 0.3), ylim = c(0, 0.3)))


with(df, plot(CubeVolCP.D.DiffaMC ~ IntraVolCP.D.DiffArea, col = as.factor(Class)))


# SHAP
with(df, plot(VolCP_Avg.D.InterVolIn ~ InveArea.M.DiffaMC, col = as.factor(Class),
              xlim = c(0, 0.4)))

with(df, plot(Depth_Avg.D.DiffGI ~ InveArea.M.DiffaMC, col = as.factor(Class),
              xlim = c(0, 0.4)))

with(df, plot(DiffGI ~ InveArea.M.DiffaMC, col = as.factor(Class),
              xlim = c(0, 0.4)))

with(df, plot(Inve_GI_L.D.Diff_Area_LR ~ Inve_Area_R.D.Quad_aMC_Avg, col = as.factor(Class),
              xlim = c(0, 0.7), ylim = c(0, 0.4)))

with(df, plot(Loga_Area_L.D.Inte_GI_LR ~ Inve_Area_R.D.Quad_aMC_Avg, col = as.factor(Class)))

with(df, plot(Inve_Area_R.D.Q ~ Inve_Area_R.D.Quad_aMC_Avg, col = as.factor(Class)))


# Best so Far
with(df, plot(Inve_VolIn_Avg.D.Loga_Area_Avg ~ Inve_Area_R.D.Quad_aMC_Avg, col = as.factor(Class)))


with(df, plot(Inve_VolIn_Avg.D.Loga_Area_Avg ~ Inve_Area_R.D.Quad_aMC_Avg, col = as.factor(Class)))

with(df, plot(Inta_VolCP_L.M.Cube_VolIn_Avg ~ Inte_VolCP_LR.M.Quad_VolIn_Avg, col = as.factor(Class)))

with(df, plot(Inta_VolCP_L.M.Cube_VolIn_Avg ~ VolCP_R.M.Inta_VolCP_R, col = as.factor(Class)))
with(df, plot(Inte_VolCP_LR.M.Quad_VolIn_Avg ~ VolCP_R.M.Inta_VolCP_R, col = as.factor(Class)))

# Random Forest Stratified
with(df, plot(Cube_VolCP_R.D.Inte_VolIn_RL ~ Inve_VolCP_R.D.Diff_aMC_LR, col = as.factor(Class)))
legend('topright', legend = unique(as.factor(df$Class)), col = 1:2, pch = 1, bty = 'n')

with(df, plot(Cube_VolCP_R.D.Inte_VolIn_RL ~ Loga_Area_R.M.Inte_GI_RL, col = as.factor(Class)))

# Mutual Information
with(df, plot(Inte_Area_LR.D.Quad_Area_Avg ~ Inve_VolCP_L.D.GI_Avg, col = as.factor(Class)))

with(df, plot(Loga_VolCP_L.D.Diff_Area_RL ~ Inve_VolCP_R.D.Diff_aMC_LR, col = as.factor(Class)))

# Other

with(df, plot(Inve.D.Inte_VolIn_RL ~ Inve_VolCP_R.D.Diff_aMC_LR, col = as.factor(Class)))
legend('topright', legend = unique(as.factor(df$Class)), col = 1:2, pch = 1, bty = 'n')

library(lattice)

densityplot(~Inve_VolCP_L.D.Cube_Depth_R | Class, data = df, layout = c(1, 2))

with(df, boxplot(Inve_VolCP_L.D.Cube_Depth_R ~ Class))
with(df, boxplot(Inve_VolCP_L ~ Class))
with(df, boxplot(Cube_Depth_R ~ Class))

t.test(Inve_VolCP_L.D.Cube_Depth_R ~ Class, data = df)


apply_ga <- function(selected_features, text_name){
     data_y <- as.factor(df$Class)
     data_x <- df[, selected_features]
     
     # Define your fitness function
     fitness_function <- function(features, data_x, data_y) {
          
          # Extract selected features from the dataset
          sub_data_x <- data_x[, colnames(data_x)[features == 1]]
          
          # Combine selected features with 'Class' variable into a new data frame
          df_subset <- cbind(sub_data_x, Class = data_y)
          
          # Example: Use SVM classifier and evaluate its performance
          model <- knn(train = df_subset[, -which(names(df_subset) == "Class")],
                       test = df_subset[, -which(names(df_subset) == 'Class')], # Test data (just the features)
                       cl = df_subset$Class,                                     # Response variable
                       k = 4)
          # model <- svm(Class ~ ., data = df_subset, kernel = "linear")
          
          # accuracy <- mean(predict(model, df_subset[,-ncol(df_subset)]) == df_subset$Class)
          if(is.atomic(df_subset)){return(0.01)}
          accuracy <- mean(model == df_subset$Class)
          
          # Since GA tries to maximize fitness, we return 1 - accuracy
          # return(1 - accuracy - dim(sub_data_x)[2]/n_features)
          return(1 - accuracy)
     }
     
     # Define parameters for the genetic algorithm
     population_size <- 150 # 150
     generations <- 600
     mutation_rate <- 0.01 # 0.01
     crossover_rate <- 0.8 # 0.8
     elitism_n <- 1
     n_features <- dim(data_x)[2]
     
     # Create a genetic algorithm object
     ga_result <- ga(type = "binary",
                     fitness = function(features) fitness_function(features = features, 
                                                                   data_x = data_x, 
                                                                   data_y = data_y), 
                     nBits = n_features, popSize = population_size, 
                     maxiter = generations, pcrossover = crossover_rate, 
                     pmutation = mutation_rate,
                     crossover=gabin_uCrossover,
                     elitism = elitism_n,
                     seed = 1)
     
     # Get the best feature subset
     summary(ga_result)
     
     # Following line will return the variable names of the final and best solution
     best_vars_ga <- colnames(data_x)[ga_result@solution[1,]==1]
     best_vars_ga
     
     plot(ga_result@summary[,'mean'], ylab = 'Fitness', xlab = 'Generation (n)')
     
     writeLines(as.character(colnames(data_x)[apply(ga_result@solution, 2, sum) == dim(ga_result@solution)[1]]), paste0('ml_chd/',text_name,'.txt'))
}

operation <- 'd'
for (combination in list(c('1', '2'), c('3', '4'), c('5', '6'))){
     features1 <- readLines(paste0('ml_chd/', operation, combination[1], '.txt'))
     features2 <- readLines(paste0('ml_chd/', operation, combination[2], '.txt'))
     apply_ga(c(features1, features2), paste0(operation, combination[1], combination[2]))
}

operation <- 'd'
combinations <- c('12', '34', '56')
features1 <- readLines(paste0('ml_chd/', operation, combinations[1], '.txt'))
features2 <- readLines(paste0('ml_chd/', operation, combinations[2], '.txt'))
features3 <- readLines(paste0('ml_chd/', operation, combinations[3], '.txt'))
apply_ga(c(features1, features2, features3), operation)

operation <- 'm'
combinations <- c('1', '2', '3')
features1 <- readLines(paste0('ml_chd/', operation, combinations[1], '.txt'))
features2 <- readLines(paste0('ml_chd/', operation, combinations[2], '.txt'))
features3 <- readLines(paste0('ml_chd/', operation, combinations[3], '.txt'))
apply_ga(c(features1, features2, features3), operation)


combinations <- c('d', 'm', 'bli')
features1 <- readLines(paste0('ml_chd/', combinations[1], '.txt'))
features2 <- readLines(paste0('ml_chd/', combinations[2], '.txt'))
features3 <- readLines(paste0('ml_chd/', combinations[3], '.txt'))
apply_ga(c(features1, features2, features3), 'final')

with(df, plot(VolCP_L.D.VolIn_L ~ VolCP_L.D.VolCP_R, col = as.factor(Class),
              xlim = c(0.2, 0.45), ylim = c(0.1, 0.6)))

with(df, plot(VolCP_L.D.VolCP_R ~ GI_L.L, col = as.factor(Class)))

with(df, plot(Depth_R.M.aMC_R ~ GI_L.L, col = as.factor(Class),
              xlim = c(0.3, 0.75), ylim = c(0.05, 0.7)))


with(df, plot(VolIn_L.D.VolCP_R ~ Depth_R.M.aMC_L, col = as.factor(Condition)))
legend(legend = c('CHD', 'TD'), 'topright', fill = 1:2)

with(df, plot(Depth_L ~ Depth_R, col = as.factor(Condition)))
legend(legend = c('CHD', 'TD'), 'topright', fill = 1:2)

with(df, plot(aMC_L.D.VolCP_L ~ VolIn_L.D.VolCP_R, col = as.factor(Condition)))
legend(legend = c('CHD', 'TD'), 'topright', fill = 1:2)

with(df, plot(aMC_L.D.VolCP_L ~ GI_L.I, col = as.factor(Condition)))
legend(legend = c('CHD', 'TD'), 'topright', fill = 1:2)

with(df, plot(Area_Avg.D.aMC_R ~ VolCP_R.D.VolIn_R, col = as.factor(Condition)))
with(df, plot(VolCP_R.D.VolIn_R ~ Depth_R.M.GI_R, col = as.factor(Condition)))
with(df, plot(Area_Avg.D.aMC_R ~ Depth_R.M.GI_R, col = as.factor(Condition)))
with(df, plot(Area_Avg.D.aMC_R ~ GI_L.D.Depth_Avg, col = as.factor(Condition)))

with(df, plot(Area_Avg.D.aMC_R ~ VolCP_R.D.VolIn_R, col = as.factor(Condition)))
with(df, plot(GI_R.M.Depth_R ~ VolCP_R.D.VolIn_R, col = as.factor(Condition)))
legend(legend = c('CHD', 'TD'), 'topleft', fill = 1:2)

# BEST
png('ml_chd/best_GA.png')
with(df, plot(Depth_R.M.aMC_R ~ VolCP_R.D.VolIn_R, col = as.factor(Condition)))
legend(legend = c('CHD', 'TD'), 'top', fill = 1:2, bty = 'n')
dev.off()

with(df, plot(GI_L.M.aMC_Avg ~ VolCP_R.M.GI_R, col = as.factor(Class)))
legend(legend = c('CHD', 'TD'), 'top', fill = 1:2, bty = 'n')

with(df, plot(VolIn_Avg.D.GI_L ~ VolIn_L.M.Depth_R, col = as.factor(Class)))
legend(legend = c('CHD', 'TD'), 'top', fill = 1:2, bty = 'n')

# 'VolIn_Avg-D-GI_L', 'VolIn_L-M-Depth_R', 'VolCP_L-D-Depth_Avg', 'VolCP_L-D-VolIn_L',
# 'VolIn_L-M-VolIn_R', 'VolCP_L-D-GI_R', 'VolCP_Avg-D-GI_R', 'VolIn_Avg-D-Depth_Avg'

with(df, plot(VolIn_Avg.D.GI_L ~ VolCP_L.D.Depth_Avg, col = as.factor(Class)))
legend(legend = c('CHD', 'TD'), 'topleft', fill = 1:2, bty = 'n')

with(df, plot(VolIn_Avg.D.GI_L ~ VolCP_L.D.Depth_Avg, col = as.factor(Class)))
legend(legend = c('CHD', 'TD'), 'topleft', fill = 1:2, bty = 'n')
