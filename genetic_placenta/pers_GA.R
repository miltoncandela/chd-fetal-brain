
# Function to calculate Euclidean distance between two feature vectors
euclidean_distance <- function(x, y) {
     sqrt(sum((x - y)^2))
}

# Function to calculate inter-classes separability
inter_classes_separability <- function(feature_vectors) {
     class_1_vectors <- feature_vectors[feature_vectors$Class == 'CHD', -ncol(feature_vectors)]  # Exclude the class column
     class_2_vectors <- feature_vectors[feature_vectors$Class == 'Placenta', -ncol(feature_vectors)]  # Exclude the class column
     
     total_distance <- sum(outer(colSums(class_1_vectors^2), colSums(class_2_vectors^2), '+'))
     
     # print(total_distance)
     # cross_distance <- -2 * sum(class_1_vectors %*% t(class_2_vectors))
     
     return(total_distance / (ncol(class_1_vectors) * ncol(class_2_vectors)))
     # return(total_distance + cross_distance)
}

# Function to calculate intra-class closeness
intra_class_closeness <- function(feature_vectors) {
     class_1_vectors <- feature_vectors[feature_vectors$Class == 'CHD', -ncol(feature_vectors)]  # Exclude the class column
     class_2_vectors <- feature_vectors[feature_vectors$Class == 'Placenta', -ncol(feature_vectors)]  # Exclude the class column
     
     total_distance_class_1 <- 0
     total_distance_class_2 <- 0
     
     for (i in 1:(ncol(class_1_vectors) - 1)) {
          for (j in (i + 1):ncol(class_1_vectors)) {
               total_distance_class_1 <- total_distance_class_1 + euclidean_distance(class_1_vectors[, i], class_1_vectors[, j])
          }
     }
     
     for (i in 1:(ncol(class_2_vectors) - 1)) {
          for (j in (i + 1):ncol(class_2_vectors)) {
               total_distance_class_2 <- total_distance_class_2 + euclidean_distance(class_2_vectors[, i], class_2_vectors[, j])
          }
     }
     
     return((total_distance_class_1 + total_distance_class_2) / (ncol(class_1_vectors) * (ncol(class_1_vectors) - 1) + ncol(class_2_vectors) * (ncol(class_2_vectors) - 1)))
}

library(GA)

df <- read.csv('ml_chd/data_comb.csv')

df <- df[,-(ncol(df) - 1)]
print(colnames(df))

data_y <- as.factor(df$Condition)
data_x <- df[,-ncol(df)]

#data_x <- data_x[,c(colnames(df)[1:18], 
#                    grep("\\.I", colnames(df), value = TRUE),
#                    grep("\\.L", colnames(df), value = TRUE))]

#data_x <- data_x[,grep("\\.D\\.", colnames(df), value = TRUE)]

#n_feat <- 100
#data_x <- data_x[,1:n_feat]

# Define your fitness function
fitness_function <- function(features, data_x, data_y) {
     
     # Extract selected features from the dataset
     sub_data_x <- data_x[, colnames(data_x)[features == 1]]
     
     # Combine selected features with 'Class' variable into a new data frame
     df_subset <- cbind(sub_data_x, Class = data_y)
     
     # Calculate inter-class separability
     inter_sep <- inter_classes_separability(df_subset)
     
     # Calculate intra-class closeness
     # intra_closeness <- intra_class_closeness(df_subset)
     
     # Since GA tries to maximize fitness, we return 1 - accuracy
     return(inter_sep)
}

# Define parameters for the genetic algorithm
population_size <- 150 # 150
generations <- 500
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

colnames(data_x)[apply(ga_result@solution, 2, sum) == dim(ga_result@solution)[1]]

plot(ga_result@summary[,'mean'], ylab = 'Fitness', xlab = 'Generation (n)')