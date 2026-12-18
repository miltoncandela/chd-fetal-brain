

df <- read.csv('ml_chd/data_comb_norm.csv')
df_subset <- df[,c('Condition', 'Depth_R.M.GI_R', 'VolCP_R.D.VolIn_R')]
df_subset[df_subset$Condition == 'Placenta','Condition'] <- 'TD'
df_subset[,'Condition'] <- as.factor(df_subset$Condition)


library(e1071)
model <- svm(Condition ~ ., data = df_subset, kernel = "linear")
accuracy <- mean(predict(model, df_subset[,-1]) == df_subset$Condition)
accuracy

library(class)
model <- knn(train = df_subset[, -1],
             test = df_subset[, -1], # Test data (just the features)
             cl = df_subset$Condition,                                     # Response variable
             k = 2)
accuracy <- mean(model == df_subset$Condition)
accuracy

library(randomForest)

model <- randomForest(Condition ~ ., data = df_subset)
accuracy <- mean(predict(model, df_subset[,-1]) == df_subset$Condition)
accuracy

library(rpart)
library(rpart.plot)

model <- rpart(Condition ~ ., data=df_subset, method = "class", control = rpart.control(maxdepth = 2))
accuracy <- mean(predict(model, df_subset[,-1], type = "class") == df_subset$Condition)
accuracy

#png('rplot.png', width = 1920, height = 1080)
rpart.plot(model)
#dev.off()

model


library(GA)
# library(mlbench) # For dataset
library(e1071)

df <- read.csv('ml_chd/data_comb.csv')

df <- df[,-(ncol(df) - 1)]
print(colnames(df))

data_y <- as.factor(df$Condition)
data_x <- df[,-ncol(df)]

data_x <- data_x[,c(colnames(df)[1:18], 
                    grep("\\.I", colnames(df), value = TRUE),
                    grep("\\.L", colnames(df), value = TRUE))]

#data_x <- data_x[,grep("\\.D\\.", colnames(df), value = TRUE)]

#n_feat <- 100
#data_x <- data_x[,1:n_feat]

# Define your fitness function
fitness_function <- function(features, data_x, data_y) {
     
     # Extract selected features from the dataset
     sub_data_x <- data_x[, colnames(data_x)[features == 1]]
     
     # Combine selected features with 'Class' variable into a new data frame
     df_subset <- cbind(sub_data_x, Class = data_y)
     
     # Example: Use SVM classifier and evaluate its performance
     model <- svm(Class ~ ., data = df_subset, kernel = "linear")
     
     # accuracy <- mean(predict(model, df_subset[,-ncol(df_subset)]) == df_subset$Class)
     if(is.atomic(df_subset)){return(0.01)}
     accuracy <- mean(predict(model, sub_data_x) == df_subset$Class)
     
     if(dim(sub_data_x)[2] > 5){
          penalty <- 5
     } else {penalty <- 0}
     
     # Since GA tries to maximize fitness, we return 1 - accuracy
     return(1 - accuracy + penalty)
}

# Define parameters for the genetic algorithm
population_size <- 100 # 150
generations <- 100
mutation_rate <- 0.02 # 0.01
crossover_rate <- 0.6 # 0.8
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

colnames(data_x)[apply(ga_result@solution, 2, sum) >= dim(ga_result@solution)[1] - 2]

plot(ga_result@summary[,'mean'], ylab = 'Fitness', xlab = 'Generation (n)')
