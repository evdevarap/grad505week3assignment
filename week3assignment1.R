data<-iris
data2<-PlantGrowth

# Question 1

sw<-data$Sepal.Width
hist(sw)
mean(sw)
median(sw)
quantile(sw, probs = 0.73)

pairs(
  x = data[, 1:4],
  lower.panel = panel.smooth,
  upper.panel = NULL, # used this to cut out the upper panel which repeated the plots, but flipped variables
  main = "Scatterplot Matrix of Iris Variables"
)

# (b) This histogram appears to be slightly skewed right. 
# So, I would expect the mean to be greater than the median since there are more higher valued observations on the right than on the left. Since the mean is affected by the values themselves, the mean gets pulled away from the true center of the histogram (median), making it greater than the median.
# (c) I was correct; the mean is 3.057333 and the median is 3.
# (d) 3.3 cm.
# (e) Based on the pair scatterplots above, the Sepal.Length and Sepal.Width variables seem to have the weakest relationship due to a more horizontal trend on that graph. The strongest relationships are between the Sepal.Length and Petal.Length and Petal.Length and Petal.Width pairs of variables due to a more diagonal trend between the points on those graphs.

# Question 2

w<-data2$weight
g<-data2$group
breaks_sequence <- seq(from = 3.3, to = max(w) + 0.3, by = 0.3)
hist(w,breaks=breaks_sequence)
boxplot(formula=w~g,data=data2)

min_trt2_weight <- min(w[g == "trt2"])
trt1_weights <- w[g == "trt1"]
count_below_min <- sum(trt1_weights < min_trt2_weight)
percentage<-(count_below_min / length(trt1_weights)) * 100
percentage

filtered_data <- data2[data2$weight > 5.5, ]
group_counts <- table(filtered_data$group)
colors <- c("red", "blue","gold")

barplot(
  height = group_counts,
  main = "Group Frequencies for Plants with Weight > 5.5",
  xlab = "Group",
  ylab = "Count",
  col = colors
)

# (c) About 75% of the trt1 weights are below the minimum trt2 weight becuase the minimum of the trt2 group lines up with the Q3 (75th) quartile of the trt1 group.
# (d) The exact percentage is 80%.