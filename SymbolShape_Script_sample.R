source("SymbolShape_Script_geom_custom_point.R")

library(grid)
library(ggplot2)

set.seed(24) #18

num_points = 90

df_sample <- data.frame(
  x = runif(num_points,-5,5),
  y = runif(num_points,-5,5),
  shape = sample(c(21:23,26:30), num_points, replace = TRUE),
  grp = factor(sample(c("A","B","C","D","E","F"), num_points, replace = TRUE))
)

ggplot(df_sample, aes(x, y, shape = shape, fill = grp)) +
  geom_custom_point(size = 3, stroke = 1, colour = "black", alpha=1) +
  
#ggplot(df_sample, aes(x, y, shape = shape)) +
#  geom_custom_point(size = 3, stroke = 1, colour = "black", fill = "darkgray", alpha=1) +
  
  scale_shape_identity(
    guide = "legend",
    breaks = sort(unique(df_sample$shape))
  ) +
  labs(x = NULL, y = NULL) +
  coord_equal()

# ggsave(filename = "SymbolShape_Figure.png")
