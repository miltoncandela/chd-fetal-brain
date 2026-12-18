
library(GA)
# library(mlbench) # For dataset
library(class)

df <- read.csv('C:/Users/Milton/PycharmProjects/ml_chd/data_GW_comb_norm.csv')
df <- df[,-c(ncol(df) - 1, ncol(df) - 2)]

data_y <- as.factor(df$Class)

n_feat <- 51

for (n_iter in 1:3){
     data_x <- df[,-ncol(df)]
     
     text_name <- paste0('m', n_iter)
     data_x <- data_x[,grep("\\.M\\.", colnames(df), value = TRUE)]
     data_x <- data_x[,((n_iter-1)*(n_feat) + 1):(n_iter*n_feat)]
     
     # text_name <- 'bli'
     # data_x <- data_x[,c(colnames(df)[1:18], grep("\\.I", colnames(df), value = TRUE), grep("\\.L", colnames(df), value = TRUE))]
     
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
     print(colnames(data_x)[apply(ga_result@solution, 2, sum) == dim(ga_result@solution)[1]])
     
     writeLines(as.character(colnames(data_x)[apply(ga_result@solution, 2, sum) == dim(ga_result@solution)[1]]), paste0('ml_chd/',text_name,'.txt'))
}