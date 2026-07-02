library(needs)
needs(readr,
      dplyr,
      ggplot2,
      corrplot,
      gridExtra,
      pROC,
      MASS,
      caTools,
      caret,
      caretEnsemble,
      doMC)

data1<- read.csv(file.choose(),header = T)
str(data1)

data<- scale(data1[,3:ncol(data1)])

data1$diagnosis <- as.factor(data1$diagnosis)
# the 33 column is not right
data[,33] <- NULL



summary(data)

prop.table(table(data$diagnosis))


library(corrplot)
corr_mat <- cor(data[,3:ncol(data)])
corrplot(corr_mat)
























#============================================================
# Rattle timestamp: 2017-04-16 18:09:40 x86_64-pc-linux-gnu 

# The 'gplots' package provides the 'barplot2' function.

library(gplots, quietly=TRUE)

#============================================================
# Rattle timestamp: 2017-04-16 18:09:40 x86_64-pc-linux-gnu 

# Bar Plot 

# Generate the summary data for plotting.

ds <- rbind(summary(na.omit(crs$dataset[,]$diagnosis)))

# Sort the entries.

ord <- order(ds[1,], decreasing=TRUE)

# Plot the data.

bp <-  barplot2(ds[,ord], beside=TRUE, ylab="Frequency", xlab="diagnosis", ylim=c(0, 428), col=c("hotpink4","lightcyan2"))

# Add the actual frequencies.

text(bp, ds[,ord]+14, ds[,ord])

# Add a title to the plot.

title(main="Distribution of diagnosis")













#============================================================
# Rattle timestamp: 2017-04-16 18:25:21 x86_64-pc-linux-gnu 

# Display histogram plots for the selected variables. 

# Use ggplot2 to generate histogram plot for radius_mean

library(dplyr) # Provides select().
library(ggplot2) # Provides ggplot(), aes(), geom_density(), xlab(), ggtitle(), labs().

# Generate the plot.

p01 <- crs %>%
  with(dataset[,]) %>%
  select(radius_mean, diagnosis) %>%
  ggplot(aes(x=radius_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("radius_mean") +
  ggtitle("Distribution of radius_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for texture_mean

# Generate the plot.

p02 <- crs %>%
  with(dataset[,]) %>%
  select(texture_mean, diagnosis) %>%
  ggplot(aes(x=texture_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("texture_mean") +
  ggtitle("Distribution of texture_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for perimeter_mean

# Generate the plot.

p03 <- crs %>%
  with(dataset[,]) %>%
  select(perimeter_mean, diagnosis) %>%
  ggplot(aes(x=perimeter_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("perimeter_mean") +
  ggtitle("Distribution of perimeter_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for area_mean

# Generate the plot.

p04 <- crs %>%
  with(dataset[,]) %>%
  select(area_mean, diagnosis) %>%
  ggplot(aes(x=area_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("area_mean") +
  ggtitle("Distribution of area_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for smoothness_mean

# Generate the plot.

p05 <- crs %>%
  with(dataset[,]) %>%
  select(smoothness_mean, diagnosis) %>%
  ggplot(aes(x=smoothness_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("smoothness_mean") +
  ggtitle("Distribution of smoothness_mean by diagnosis") +
  labs(fill="diagnosis", y="Totla count")

# Use ggplot2 to generate histogram plot for compactness_mean

# Generate the plot.

p06 <- crs %>%
  with(dataset[,]) %>%
  select(compactness_mean, diagnosis) %>%
  ggplot(aes(x=compactness_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("compactness_mean") +
  ggtitle("Distribution of compactness_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for concavity_mean

# Generate the plot.

p07 <- crs %>%
  with(dataset[,]) %>%
  select(concavity_mean, diagnosis) %>%
  ggplot(aes(x=concavity_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("concavity_mean") +
  ggtitle("Distribution of concavity_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for concave.points_mean

# Generate the plot.

p08 <- crs %>%
  with(dataset[,]) %>%
  select(concave.points_mean, diagnosis) %>%
  ggplot(aes(x=concave.points_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("concave.points_mean") +
  ggtitle("Distribution of concave.points_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for symmetry_mean

# Generate the plot.

p09 <- crs %>%
  with(dataset[,]) %>%
  select(symmetry_mean, diagnosis) %>%
  ggplot(aes(x=symmetry_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("symmetry_mean") +
  ggtitle("Distribution of symmetry_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for fractal_dimension_mean

# Generate the plot.

p10 <- crs %>%
  with(dataset[,]) %>%
  select(fractal_dimension_mean, diagnosis) %>%
  ggplot(aes(x=fractal_dimension_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("fractal_dimension_mean") +
  ggtitle("Distribution of fractal_dimension_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Display the plots.

library(gridExtra) # Provides grid.arrange().

grid.arrange(p01, p02, p03, p04, p05, p06, p07, p08, p09, p10)
















#scaled data.

#============================================================
# Rattle timestamp: 2017-04-17 09:17:29 x86_64-pc-linux-gnu 

# Display histogram plots for the selected variables. 

# Use ggplot2 to generate histogram plot for RRC_radius_mean

library(dplyr) # Provides select().
library(ggplot2) # Provides ggplot(), aes(), geom_density(), xlab(), ggtitle(), labs().

# Generate the plot.

p01 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_radius_mean, diagnosis) %>%
  ggplot(aes(x=RRC_radius_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("radius_mean") +
  ggtitle("Distribution of radius_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_texture_mean

# Generate the plot.

p02 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_texture_mean, diagnosis) %>%
  ggplot(aes(x=RRC_texture_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("texture_mean") +
  ggtitle("Distribution of texture_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_perimeter_mean

# Generate the plot.

p03 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_perimeter_mean, diagnosis) %>%
  ggplot(aes(x=RRC_perimeter_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("perimeter_mean") +
  ggtitle("Distribution of perimeter_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_area_mean

# Generate the plot.

p04 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_area_mean, diagnosis) %>%
  ggplot(aes(x=RRC_area_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("area_mean") +
  ggtitle("Distribution of area_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_smoothness_mean

# Generate the plot.

p05 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_smoothness_mean, diagnosis) %>%
  ggplot(aes(x=RRC_smoothness_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("smoothness_mean") +
  ggtitle("Distribution of moothness_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_compactness_mean

# Generate the plot.

p06 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_compactness_mean, diagnosis) %>%
  ggplot(aes(x=RRC_compactness_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("compactness_mean") +
  ggtitle("Distribution of compactness_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_concavity_mean

# Generate the plot.

p07 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_concavity_mean, diagnosis) %>%
  ggplot(aes(x=RRC_concavity_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("concavity_mean") +
  ggtitle("Distribution of concavity_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_concave.points_mean

# Generate the plot.

p08 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_concave.points_mean, diagnosis) %>%
  ggplot(aes(x=RRC_concave.points_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("concave.points_mean") +
  ggtitle("Distribution of concave.points_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_symmetry_mean

# Generate the plot.

p09 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_symmetry_mean, diagnosis) %>%
  ggplot(aes(x=RRC_symmetry_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("symmetry_mean") +
  ggtitle("Distribution of symmetry_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Use ggplot2 to generate histogram plot for RRC_fractal_dimension_mean

# Generate the plot.

p10 <- crs %>%
  with(dataset[,]) %>%
  select(RRC_fractal_dimension_mean, diagnosis) %>%
  ggplot(aes(x=RRC_fractal_dimension_mean)) +
  geom_histogram(lty=3) +
  geom_histogram(aes(fill=diagnosis, colour=diagnosis), alpha=0.55) +
  xlab("fractal_dimension_mean") +
  ggtitle("Distribution of fractal_dimension_mean by diagnosis") +
  labs(fill="diagnosis", y="Total count")

# Display the plots.

library(gridExtra) # Provides grid.arrange().

grid.arrange(p01, p02, p03, p04, p05, p06, p07, p08, p09, p10)











library(corrplot)
library(Hmisc)
library(rmarkdown)
library(caTools)
library(stringr)
library(randomForest)
library(readr) # CSV file I/O, e.g. the read_csv function
library(caTools)
library(rpart.plot)
library(Amelia)
library(dplyr)

boobs <- read.csv(file.choose(),header=T)
str(boobs)

boobs$ids <- boobs$id
boobs$id <- NULL

str(boobs)

boob.cor <- test <-boobs[,1:31]
boob.cor$diagnosis <- as.numeric(boobs$diagnosis)
B <- cor(boob.cor)
corrplot(B, method="circle")

library(ggplot2)


par( mfrow=c(1,2) )
p01<-ggplot(boobs,aes(perimeter_mean, area_mean)) + 
  geom_point(aes(color=factor(diagnosis)),alpha=0.5) + 
  scale_fill_discrete(name="diagnosis", breaks=c("0", "1"), labels=c("M", "B")) + labs(title = "diagnosis based on perimeter and area mean")

p02<-ggplot(boobs,aes(symmetry_mean, smoothness_se)) + 
  geom_point(aes(color=factor(diagnosis)),alpha=0.5) + 
  scale_fill_discrete(name="diagnosis", breaks=c("0", "1"), labels=c("M", "B")) + labs(title = "diagnosis based on symetry and smoothness")

library(gridExtra) # Provides grid.arrange().

grid.arrange(p01, p02,left=T)
















































































#============================================================
# Rattle timestamp: 2017-04-18 09:27:24 x86_64-pc-linux-gnu 

# Display box plots for the selected variables. 

# Use ggplot2 to generate box plot for radius_mean

library(ggplot2) # Provides ggplot(), aes(), geom_boxplot(), stat_summary(), xlab(), ggtitle(), theme().

# Generate a box plot.

p01 <- crs %>%
  with(dataset[sample,]) %>%
  ggplot(aes(y=radius_mean)) +
  geom_boxplot(aes(x="All"), notch=TRUE, fill="grey") +
  stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8) +
  geom_boxplot(aes(x=diagnosis, fill=diagnosis), notch=TRUE) +
  stat_summary(aes(x=diagnosis), fun.y=mean, geom="point", shape=8) +
  xlab("diagnosis\n\nRattle 2017-E-O-18 09:27:24 senya") +
  ggtitle("Distribution of radius_mean (sample)\nby diagnosis") +
  theme(legend.position="none")

# Use ggplot2 to generate box plot for texture_mean

# Generate a box plot.

p02 <- crs %>%
  with(dataset[sample,]) %>%
  ggplot(aes(y=texture_mean)) +
  geom_boxplot(aes(x="All"), notch=TRUE, fill="grey") +
  stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8) +
  geom_boxplot(aes(x=diagnosis, fill=diagnosis), notch=TRUE) +
  stat_summary(aes(x=diagnosis), fun.y=mean, geom="point", shape=8) +
  xlab("diagnosis\n\nRattle 2017-E-O-18 09:27:24 senya") +
  ggtitle("Distribution of texture_mean (sample)\nby diagnosis") +
  theme(legend.position="none")

# Display the plots.

library(gridExtra) # Provides grid.arrange().

grid.arrange(p01, p02)
