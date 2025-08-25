###the distribution and relationships between variables relevant to MPG###
#Load Dataset

data("mtcars")

#Load libraries

library(ggplot2)
library(dplyr)
library(rlang)

#Distribution of MPG 
ggplot(mtcars, aes(x = mpg)) +
  geom_histogram(binwidth = 2, fill = "#689B8A", color = "black") +
  labs(title = "Distribution of MPG", x = "MPG", y = "Count")

#Correlation with MPG 
cor_mpg <- cor(mtcars, use = "complete.obs")["mpg", ]
print("Correlation of variables with MPG:")
print(sort(cor_mpg, decreasing = TRUE))

#Scatterplots with regression lines
# (show relationships with key variables)
# Select top 3 strongest negative correlates

cor_sorted <- sort(cor_mpg)
top_neg <- names(cor_sorted[1:3])   # usually wt, cyl, disp

for (var in top_neg) {
  p <- ggplot(mtcars, aes_string(x = var, y = "mpg")) +
    geom_point(color = "darkblue", size = 3) +
    geom_smooth(method = "lm", se = FALSE, color = "red") +
    labs(title = paste("MPG vs", var),
         x = var, y = "MPG")
  print(p)
}
  
#Boxplot: MPG by Transmission
  
mtcars$am <- factor(mtcars$am, labels = c("Automatic", "Manual"))
  
  ggplot(mtcars, aes(x = am, y = mpg, fill = am)) +
    geom_boxplot() +
    labs(title = "MPG by Transmission",
         x = "Transmission", y = "MPG") +
    scale_fill_manual(values = c("#C71E64", "#239BA7"))



###the strength of these relationships with Pearson’s correlation###
# Pearson correlations of all variables with MPG

cor_mpg<- cor(mtcars, use = "complete.obs")["mpg",]
cor_mpg_sorted <- sort(cor_mpg,decreasing = TRUE)

print("Pearson Correlation of variables with MPG:")
print(cor_mpg_sorted)

# Visualize with bar plot

library(ggplot2)
df_corr <- data.frame(variable = names(cor_mpg_sorted),
                      correlation = cor_mpg_sorted)

ggplot(df_corr, aes(x = reorder(variable, correlation), y = correlation)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Pearson Correlation with MPG",
       x = "Variable", y = "Correlation")

###Which variables have the strongest positive and negative relationships with MPG.###

# Correlation of mpg with all other variables
cor_mpg <- cor(mtcars, use = "complete.obs")["mpg", ]

# Remove mpg itself
cor_mpg<- cor_mpg[names(cor_mpg)!= "mpg"]

# Find strongest positive & negative correlations

strongest_positive <- names(which.max(cor_mpg))
strongest_negative <- names(which.min(cor_mpg))

cat("Strongest positive relationship with MPG:",strongest_positive,"=", round(max(cor_mpg),3),"\n")
cat("Strongest negative relationship with MPG:",strongest_negative, "=",round(min(cor_mpg),3),"\n")

# Visualization
# MPG vs Strongest Positive (drat)
p1 <- ggplot(mtcars, aes(x = !!sym(strongest_positive), y = mpg)) +
  geom_point(color = "#2c7bb6", size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = paste("MPG vs", strongest_positive, "(Positive Relationship)"),
       x = strongest_positive, y = "Miles per Gallon")
print(p1)

# MPG vs Strongest Negative
p2 <- ggplot(mtcars, aes(x = !!sym(strongest_negative), y = mpg)) +
  geom_point(color = "#d7191c", size = 3) +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(title = paste("MPG vs", strongest_negative, "(Negative Relationship)"),
       x = strongest_negative, y = "Miles per Gallon")
print(p2)