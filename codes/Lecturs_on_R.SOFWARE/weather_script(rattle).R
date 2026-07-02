# Rattle is Copyright (c) 2006-2015 Togaware Pty Ltd.

#============================================================
# Rattle timestamp: 2015-07-29 18:57:09 x86_64-pc-linux-gnu 

# Rattle version 3.5.0 user 'eghan'

# Export this log textview to a file using the Export button or the Tools 
# menu to save a log of all activity. This facilitates repeatability. Exporting 
# to file 'myrf01.R', for example, allows us to the type in the R Console 
# the command source('myrf01.R') to repeat the process automatically. 
# Generally, we may want to edit the file to suit our needs. We can also directly 
# edit this current log textview to record additional information before exporting. 
 
# Saving and loading projects also retains this log.

library(rattle)

# This log generally records the process of building a model. However, with very 
# little effort the log can be used to score a new dataset. The logical variable 
# 'building' is used to toggle between generating transformations, as when building 
# a model, and simply using the transformations, as when scoring a dataset.

building <- TRUE
scoring  <- ! building


# A pre-defined value is used to reset the random seed so that results are repeatable.

crv$seed <- 42 

#============================================================
# Rattle timestamp: 2015-07-29 18:58:27 x86_64-pc-linux-gnu 

# Load the data.

crs$dataset <- read.csv("file:///home/eghan/R/x86_64-pc-linux-gnu-library/3.2/rattle/csv/weather.csv", na.strings=c(".", "NA", "", "?"), strip.white=TRUE, encoding="UTF-8")

#============================================================
# Rattle timestamp: 2015-07-29 18:58:27 x86_64-pc-linux-gnu 

# Note the user selections. 

# Build the training/validate/test datasets.

set.seed(crv$seed) 
crs$nobs <- nrow(crs$dataset) # 366 observations 
crs$sample <- crs$train <- sample(nrow(crs$dataset), 0.7*crs$nobs) # 256 observations
crs$validate <- sample(setdiff(seq_len(nrow(crs$dataset)), crs$train), 0.15*crs$nobs) # 54 observations
crs$test <- setdiff(setdiff(seq_len(nrow(crs$dataset)), crs$train), crs$validate) # 56 observations

# The following variable selections have been noted.

crs$input <- c("MinTemp", "MaxTemp", "Rainfall", "Evaporation",
     "Sunshine", "WindGustDir", "WindGustSpeed", "WindDir9am",
     "WindDir3pm", "WindSpeed9am", "WindSpeed3pm", "Humidity9am",
     "Humidity3pm", "Pressure9am", "Pressure3pm", "Cloud9am",
     "Cloud3pm", "Temp9am", "Temp3pm", "RainToday")

crs$numeric <- c("MinTemp", "MaxTemp", "Rainfall", "Evaporation",
     "Sunshine", "WindGustSpeed", "WindSpeed9am", "WindSpeed3pm",
     "Humidity9am", "Humidity3pm", "Pressure9am", "Pressure3pm",
     "Cloud9am", "Cloud3pm", "Temp9am", "Temp3pm")

crs$categoric <- c("WindGustDir", "WindDir9am", "WindDir3pm", "RainToday")

crs$target  <- "RainTomorrow"
crs$risk    <- "RISK_MM"
crs$ident   <- "Date"
crs$ignore  <- "Location"
crs$weights <- NULL

#============================================================
# Rattle timestamp: 2015-07-29 19:05:43 x86_64-pc-linux-gnu 

# Decision Tree 

# The 'rpart' package provides the 'rpart' function.

library(rpart, quietly=TRUE)

# Reset the random number seed to obtain the same results each time.

set.seed(crv$seed)

# Build the Decision Tree model.

crs$rpart <- rpart(RainTomorrow ~ .,
    data=crs$dataset[crs$train, c(crs$input, crs$target)],
    method="class",
    parms=list(split="information"),
    control=rpart.control(usesurrogate=0, 
        maxsurrogate=0))

# Generate a textual view of the Decision Tree model.

print(crs$rpart)
printcp(crs$rpart)
cat("\n")

# Time taken: 0.08 secs

# List the rules from the tree using a Rattle support function.

asRules(crs$rpart)

#============================================================
# Rattle timestamp: 2015-07-29 19:07:57 x86_64-pc-linux-gnu 

# Plot the resulting Decision Tree. 

# We use the rpart.plot package.

fancyRpartPlot(crs$rpart, main="Decision Tree weather.csv $ RainTomorrow")

#============================================================
# Rattle timestamp: 2015-07-29 19:14:10 x86_64-pc-linux-gnu 

# Note the user selections. 

# Build the training/validate/test datasets.

set.seed(crv$seed) 
crs$nobs <- nrow(crs$dataset) # 366 observations 
crs$sample <- crs$train <- sample(nrow(crs$dataset), 0.7*crs$nobs) # 256 observations
crs$validate <- sample(setdiff(seq_len(nrow(crs$dataset)), crs$train), 0.15*crs$nobs) # 54 observations
crs$test <- setdiff(setdiff(seq_len(nrow(crs$dataset)), crs$train), crs$validate) # 56 observations

# The following variable selections have been noted.

crs$input <- c("MinTemp", "MaxTemp", "Rainfall", "Evaporation",
     "Sunshine", "WindGustDir", "WindGustSpeed", "WindDir9am",
     "WindDir3pm", "WindSpeed9am", "WindSpeed3pm", "Humidity9am",
     "Humidity3pm", "Pressure9am", "Pressure3pm", "Cloud9am",
     "Cloud3pm", "Temp9am", "Temp3pm", "RainToday")

crs$numeric <- c("MinTemp", "MaxTemp", "Rainfall", "Evaporation",
     "Sunshine", "WindGustSpeed", "WindSpeed9am", "WindSpeed3pm",
     "Humidity9am", "Humidity3pm", "Pressure9am", "Pressure3pm",
     "Cloud9am", "Cloud3pm", "Temp9am", "Temp3pm")

crs$categoric <- c("WindGustDir", "WindDir9am", "WindDir3pm", "RainToday")

crs$target  <- "RainTomorrow"
crs$risk    <- "RISK_MM"
crs$ident   <- "Date"
crs$ignore  <- "Location"
crs$weights <- NULL

#============================================================
# Rattle timestamp: 2015-07-29 19:15:15 x86_64-pc-linux-gnu 

# The 'gplots' package provides the 'barplot2' function.

library(gplots, quietly=TRUE)

#============================================================
# Rattle timestamp: 2015-07-29 19:15:15 x86_64-pc-linux-gnu 

# Bar Plot 

# Generate the summary data for plotting.

ds <- rbind(summary(na.omit(crs$dataset[crs$sample,]$RainTomorrow)),
    summary(na.omit(crs$dataset[crs$sample,][crs$dataset[crs$sample,]$RainTomorrow=="No",]$RainTomorrow)),
    summary(na.omit(crs$dataset[crs$sample,][crs$dataset[crs$sample,]$RainTomorrow=="Yes",]$RainTomorrow)))

# Sort the entries.

ord <- order(ds[1,], decreasing=TRUE)

# Plot the data.

bp <-  barplot2(ds[,ord], beside=TRUE, ylab="Frequency", xlab="RainTomorrow", ylim=c(0, 258), col=colorspace::rainbow_hcl(3))

# Add the actual frequencies.

text(bp, ds[,ord]+9, ds[,ord])

# Add a legend to the plot.

legend("topright", bty="n", c("All","No","Yes"),  fill=colorspace::rainbow_hcl(3))

# Add a title to the plot.

title(main="Distribution of RainTomorrow (sample)\nby RainTomorrow",
    sub=paste("Rattle", format(Sys.time(), "%Y-%b-%d %H:%M:%S"), Sys.info()["user"]))

#============================================================
# Rattle timestamp: 2015-07-29 19:18:25 x86_64-pc-linux-gnu 

# Box Plot 

# The 'ggplot2' package provides the 'ggplot' function.

library(ggplot2)

# Box Plot for MinTemp

p <- ggplot(with(crs, dataset[sample,]), aes(y=MinTemp))
p <- p + geom_boxplot(aes(x="All"), notch=TRUE, fill="grey")
p <- p + stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8)
p <- p + geom_boxplot(aes(x=RainTomorrow, fill=RainTomorrow), notch=TRUE)
p <- p + stat_summary(aes(x=RainTomorrow), fun.y=mean, geom="point", shape=8)
p <- p + xlab("RainTomorrow\n\nRattle 2015-Jul-29 19:18:25 eghan")
p <- p + ggtitle("Distribution of MinTemp (sample)\nby RainTomorrow")
p <- p + theme(legend.position="none")
print(p)

# Box Plot for Sunshine

p <- ggplot(with(crs, dataset[sample,]), aes(y=Sunshine))
p <- p + geom_boxplot(aes(x="All"), notch=TRUE, fill="grey")
p <- p + stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8)
p <- p + geom_boxplot(aes(x=RainTomorrow, fill=RainTomorrow), notch=TRUE)
p <- p + stat_summary(aes(x=RainTomorrow), fun.y=mean, geom="point", shape=8)
p <- p + xlab("RainTomorrow\n\nRattle 2015-Jul-29 19:18:26 eghan")
p <- p + ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow")
p <- p + theme(legend.position="none")
print(p)

#============================================================
# Rattle timestamp: 2015-07-29 19:18:26 x86_64-pc-linux-gnu 

# Histogram Plots 

# The 'ggplot2' package provides the 'ggplot' function.

library(ggplot2)

# The 'dplyr' package provides the 'select' function.

library(dplyr)

# Histogram Plot for MinTemp

ar <- range(with(crs, select(dataset[sample,], MinTemp)))
bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$MinTemp))
p  <- ggplot(with(crs, select(dataset[sample,], MinTemp, RainTomorrow)), aes(x=MinTemp)) +
      geom_histogram(aes(y=..density..), binwidth=bw, fill="grey", colour="black") +
      geom_density(aes(colour=RainTomorrow)) +
      xlab("MinTemp\n\nRattle 2015-Jul-29 19:18:27 eghan") +
      ggtitle("Distribution of MinTemp (sample)\nby RainTomorrow") +
      labs(colour="", y="Density")
print(p)

# Histogram Plot for Sunshine

ar <- range(with(crs, select(dataset[sample,], Sunshine)))
bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$Sunshine))
p  <- ggplot(with(crs, select(dataset[sample,], Sunshine, RainTomorrow)), aes(x=Sunshine)) +
      geom_histogram(aes(y=..density..), binwidth=bw, fill="grey", colour="black") +
      geom_density(aes(colour=RainTomorrow)) +
      xlab("Sunshine\n\nRattle 2015-Jul-29 19:18:27 eghan") +
      ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow") +
      labs(colour="", y="Density")
print(p)

#============================================================
# Rattle timestamp: 2015-07-29 19:19:48 x86_64-pc-linux-gnu 

# Box Plot 

# The 'ggplot2' package provides the 'ggplot' function.

library(ggplot2)

# Box Plot for MaxTemp

p <- ggplot(with(crs, dataset[sample,]), aes(y=MaxTemp))
p <- p + geom_boxplot(aes(x="All"), notch=TRUE, fill="grey")
p <- p + stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8)
p <- p + geom_boxplot(aes(x=RainTomorrow, fill=RainTomorrow), notch=TRUE)
p <- p + stat_summary(aes(x=RainTomorrow), fun.y=mean, geom="point", shape=8)
p <- p + xlab("RainTomorrow\n\nRattle 2015-Jul-29 19:19:48 eghan")
p <- p + ggtitle("Distribution of MaxTemp (sample)\nby RainTomorrow")
p <- p + theme(legend.position="none")
print(p)

# Box Plot for Sunshine

p <- ggplot(with(crs, dataset[sample,]), aes(y=Sunshine))
p <- p + geom_boxplot(aes(x="All"), notch=TRUE, fill="grey")
p <- p + stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8)
p <- p + geom_boxplot(aes(x=RainTomorrow, fill=RainTomorrow), notch=TRUE)
p <- p + stat_summary(aes(x=RainTomorrow), fun.y=mean, geom="point", shape=8)
p <- p + xlab("RainTomorrow\n\nRattle 2015-Jul-29 19:19:48 eghan")
p <- p + ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow")
p <- p + theme(legend.position="none")
print(p)

#============================================================
# Rattle timestamp: 2015-07-29 19:19:48 x86_64-pc-linux-gnu 

# Histogram Plots 

# The 'ggplot2' package provides the 'ggplot' function.

library(ggplot2)

# The 'dplyr' package provides the 'select' function.

library(dplyr)

# Histogram Plot for MaxTemp

ar <- range(with(crs, select(dataset[sample,], MaxTemp)))
bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$MaxTemp))
p  <- ggplot(with(crs, select(dataset[sample,], MaxTemp, RainTomorrow)), aes(x=MaxTemp)) +
      geom_histogram(aes(y=..density..), binwidth=bw, fill="grey", colour="black") +
      geom_density(aes(colour=RainTomorrow)) +
      xlab("MaxTemp\n\nRattle 2015-Jul-29 19:19:48 eghan") +
      ggtitle("Distribution of MaxTemp (sample)\nby RainTomorrow") +
      labs(colour="", y="Density")
print(p)

# Histogram Plot for Sunshine

ar <- range(with(crs, select(dataset[sample,], Sunshine)))
bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$Sunshine))
p  <- ggplot(with(crs, select(dataset[sample,], Sunshine, RainTomorrow)), aes(x=Sunshine)) +
      geom_histogram(aes(y=..density..), binwidth=bw, fill="grey", colour="black") +
      geom_density(aes(colour=RainTomorrow)) +
      xlab("Sunshine\n\nRattle 2015-Jul-29 19:19:49 eghan") +
      ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow") +
      labs(colour="", y="Density")
print(p)

#============================================================
# Rattle timestamp: 2015-07-29 19:26:52 x86_64-pc-linux-gnu 

# Box Plot 

# The 'ggplot2' package provides the 'ggplot' function.

library(ggplot2)

# Box Plot for MaxTemp

p <- ggplot(with(crs, dataset[sample,]), aes(y=MaxTemp))
p <- p + geom_boxplot(aes(x="All"), notch=TRUE, fill="grey")
p <- p + stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8)
p <- p + geom_boxplot(aes(x=RainTomorrow, fill=RainTomorrow), notch=TRUE)
p <- p + stat_summary(aes(x=RainTomorrow), fun.y=mean, geom="point", shape=8)
p <- p + xlab("RainTomorrow\n\nRattle 2015-Jul-29 19:26:52 eghan")
p <- p + ggtitle("Distribution of MaxTemp (sample)\nby RainTomorrow")
p <- p + theme(legend.position="none")
print(p)

# Box Plot for Sunshine

p <- ggplot(with(crs, dataset[sample,]), aes(y=Sunshine))
p <- p + geom_boxplot(aes(x="All"), notch=TRUE, fill="grey")
p <- p + stat_summary(aes(x="All"), fun.y=mean, geom="point", shape=8)
p <- p + geom_boxplot(aes(x=RainTomorrow, fill=RainTomorrow), notch=TRUE)
p <- p + stat_summary(aes(x=RainTomorrow), fun.y=mean, geom="point", shape=8)
p <- p + xlab("RainTomorrow\n\nRattle 2015-Jul-29 19:26:52 eghan")
p <- p + ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow")
p <- p + theme(legend.position="none")
print(p)

#============================================================
# Rattle timestamp: 2015-07-29 19:26:53 x86_64-pc-linux-gnu 

# Histogram Plots 

# The 'ggplot2' package provides the 'ggplot' function.

library(ggplot2)

# The 'dplyr' package provides the 'select' function.

library(dplyr)

# Histogram Plot for MaxTemp

ar <- range(with(crs, select(dataset[sample,], MaxTemp)))
bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$MaxTemp))
p  <- ggplot(with(crs, select(dataset[sample,], MaxTemp, RainTomorrow)), aes(x=MaxTemp)) +
      geom_histogram(aes(y=..density..), binwidth=bw, fill="grey", colour="black") +
      geom_density(aes(colour=RainTomorrow)) +
      xlab("MaxTemp\n\nRattle 2015-Jul-29 19:26:53 eghan") +
      ggtitle("Distribution of MaxTemp (sample)\nby RainTomorrow") +
      labs(colour="", y="Density")
print(p)

# Histogram Plot for Sunshine

ar <- range(with(crs, select(dataset[sample,], Sunshine)))
bw <- (ar[2]-ar[1])/nclass.FD(with(crs, dataset[sample,]$Sunshine))
p  <- ggplot(with(crs, select(dataset[sample,], Sunshine, RainTomorrow)), aes(x=Sunshine)) +
      geom_histogram(aes(y=..density..), binwidth=bw, fill="grey", colour="black") +
      geom_density(aes(colour=RainTomorrow)) +
      xlab("Sunshine\n\nRattle 2015-Jul-29 19:26:53 eghan") +
      ggtitle("Distribution of Sunshine (sample)\nby RainTomorrow") +
      labs(colour="", y="Density")
print(p)

#============================================================
# Rattle timestamp: 2015-07-29 19:27:39 x86_64-pc-linux-gnu 

# The 'gplots' package provides the 'barplot2' function.

library(gplots, quietly=TRUE)

#============================================================
# Rattle timestamp: 2015-07-29 19:27:39 x86_64-pc-linux-gnu 

# Bar Plot 

# Generate the summary data for plotting.

ds <- rbind(summary(na.omit(crs$dataset[crs$sample,]$WindDir9am)),
    summary(na.omit(crs$dataset[crs$sample,][crs$dataset[crs$sample,]$RainTomorrow=="No",]$WindDir9am)),
    summary(na.omit(crs$dataset[crs$sample,][crs$dataset[crs$sample,]$RainTomorrow=="Yes",]$WindDir9am)))

# Sort the entries.

ord <- order(ds[1,], decreasing=TRUE)

# Plot the data.

bp <-  barplot2(ds[,ord], beside=TRUE, ylab="Frequency", xlab="WindDir9am", ylim=c(0, 40), col=colorspace::rainbow_hcl(3))

# Add a legend to the plot.

legend("topright", bty="n", c("All","No","Yes"),  fill=colorspace::rainbow_hcl(3))

# Add a title to the plot.

title(main="Distribution of WindDir9am (sample)\nby RainTomorrow",
    sub=paste("Rattle", format(Sys.time(), "%Y-%b-%d %H:%M:%S"), Sys.info()["user"]))

#============================================================
# Rattle timestamp: 2015-07-29 19:27:39 x86_64-pc-linux-gnu 

# Dot Plot 

# Generate the summary data for the plot.

ds <- rbind(summary(na.omit(crs$dataset[crs$sample,]$WindDir9am)),
    summary(na.omit(crs$dataset[crs$sample,][crs$dataset[crs$sample,]$RainTomorrow=="No",]$WindDir9am)),
    summary(na.omit(crs$dataset[crs$sample,][crs$dataset[crs$sample,]$RainTomorrow=="Yes",]$WindDir9am)))

# Sort the entries.

ord <- order(ds[1,], decreasing=TRUE)

# Plot the data.

dotchart(ds[nrow(ds):1,ord], main="Distribution of WindDir9am (sample)\nby RainTomorrow", sub="Rattle 2015-Jul-29 19:27:39 eghan", col=rev(colorspace::rainbow_hcl(3)), labels="", xlab="Frequency", ylab="WindDir9am", pch=c(1:2, 19))

# Add a legend.

legend("bottomright", bty="n", c("All","No","Yes"), col=colorspace::rainbow_hcl(3), pch=c(19, 2:1))

#============================================================
# Rattle timestamp: 2015-07-29 19:27:39 x86_64-pc-linux-gnu 

# Mosaic Plot 

# Generate the table data for plotting.

ds <- table(crs$dataset[crs$sample,]$WindDir9am, crs$dataset[crs$sample,]$RainTomorrow)

# Sort the entries.

ord <- order(apply(ds, 1, sum), decreasing=TRUE)

# Plot the data.

mosaicplot(ds[ord,], main="Mosaic of WindDir9am (sample)
by RainTomorrow", sub="Rattle 2015-Jul-29 19:27:39 eghan", color=colorspace::rainbow_hcl(3)[-1], cex=0.7, xlab="WindDir9am", ylab="RainTomorrow")

#============================================================
# Rattle timestamp: 2015-07-29 19:34:26 x86_64-pc-linux-gnu 

# Decision Tree 

# The 'rpart' package provides the 'rpart' function.

library(rpart, quietly=TRUE)

# Reset the random number seed to obtain the same results each time.

set.seed(crv$seed)

# Build the Decision Tree model.

crs$rpart <- rpart(RainTomorrow ~ .,
    data=crs$dataset[crs$train, c(crs$input, crs$target)],
    method="class",
    parms=list(split="information"),
    control=rpart.control(usesurrogate=0, 
        maxsurrogate=0))

# Generate a textual view of the Decision Tree model.

print(crs$rpart)
printcp(crs$rpart)
cat("\n")

# Time taken: 0.03 secs

#============================================================
# Rattle timestamp: 2015-07-29 19:35:56 x86_64-pc-linux-gnu 

# Evaluate model performance. 

# Generate an Error Matrix for the Decision Tree model.

# Obtain the response from the Decision Tree model.

crs$pr <- predict(crs$rpart, newdata=crs$dataset[crs$test, c(crs$input, crs$target)], type="class")

# Generate the confusion matrix showing counts.

table(crs$dataset[crs$test, c(crs$input, crs$target)]$RainTomorrow, crs$pr,
        dnn=c("Actual", "Predicted"))

# Generate the confusion matrix showing proportions.

pcme <- function(actual, cl)
{
  x <- table(actual, cl)
  tbl <- cbind(round(x/length(actual), 2),
               Error=round(c(x[1,2]/sum(x[1,]),
                             x[2,1]/sum(x[2,])), 2))
  names(attr(tbl, "dimnames")) <- c("Actual", "Predicted")
  return(tbl)
};
pcme(crs$dataset[crs$test, c(crs$input, crs$target)]$RainTomorrow, crs$pr)

# Calculate the overall error percentage.

overall <- function(x)
{
  if (nrow(x) == 2) 
    cat((x[1,2] + x[2,1]) / sum(x)) 
  else
    cat(1 - (x[1,rownames(x)]) / sum(x))
} 
overall(table(crs$pr, crs$dataset[crs$test, c(crs$input, crs$target)]$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

# Calculate the averaged class error percentage.

avgerr <- function(x) 
	cat(mean(c(x[1,2], x[2,1]) / apply(x, 1, sum))) 
avgerr(table(crs$pr, crs$dataset[crs$test, c(crs$input, crs$target)]$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

#============================================================
# Rattle timestamp: 2015-07-29 19:40:24 x86_64-pc-linux-gnu 

# Evaluate model performance. 

# Generate an Error Matrix for the Decision Tree model.

# Obtain the response from the Decision Tree model.

crs$pr <- predict(crs$rpart, newdata=crs$dataset, type="class")

# Generate the confusion matrix showing counts.

table(crs$dataset$RainTomorrow, crs$pr,
        dnn=c("Actual", "Predicted"))

# Generate the confusion matrix showing proportions.

pcme <- function(actual, cl)
{
  x <- table(actual, cl)
  tbl <- cbind(round(x/length(actual), 2),
               Error=round(c(x[1,2]/sum(x[1,]),
                             x[2,1]/sum(x[2,])), 2))
  names(attr(tbl, "dimnames")) <- c("Actual", "Predicted")
  return(tbl)
};
pcme(crs$dataset$RainTomorrow, crs$pr)

# Calculate the overall error percentage.

overall <- function(x)
{
  if (nrow(x) == 2) 
    cat((x[1,2] + x[2,1]) / sum(x)) 
  else
    cat(1 - (x[1,rownames(x)]) / sum(x))
} 
overall(table(crs$pr, crs$dataset$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

# Calculate the averaged class error percentage.

avgerr <- function(x) 
	cat(mean(c(x[1,2], x[2,1]) / apply(x, 1, sum))) 
avgerr(table(crs$pr, crs$dataset$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

#============================================================
# Rattle timestamp: 2015-07-29 19:41:12 x86_64-pc-linux-gnu 

# Evaluate model performance. 

# Generate an Error Matrix for the Decision Tree model.

# Obtain the response from the Decision Tree model.

crs$pr <- predict(crs$rpart, newdata=crs$dataset[crs$sample, c(crs$input, crs$target)], type="class")

# Generate the confusion matrix showing counts.

table(crs$dataset[crs$sample, c(crs$input, crs$target)]$RainTomorrow, crs$pr,
        dnn=c("Actual", "Predicted"))

# Generate the confusion matrix showing proportions.

pcme <- function(actual, cl)
{
  x <- table(actual, cl)
  tbl <- cbind(round(x/length(actual), 2),
               Error=round(c(x[1,2]/sum(x[1,]),
                             x[2,1]/sum(x[2,])), 2))
  names(attr(tbl, "dimnames")) <- c("Actual", "Predicted")
  return(tbl)
};
pcme(crs$dataset[crs$sample, c(crs$input, crs$target)]$RainTomorrow, crs$pr)

# Calculate the overall error percentage.

overall <- function(x)
{
  if (nrow(x) == 2) 
    cat((x[1,2] + x[2,1]) / sum(x)) 
  else
    cat(1 - (x[1,rownames(x)]) / sum(x))
} 
overall(table(crs$pr, crs$dataset[crs$sample, c(crs$input, crs$target)]$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

# Calculate the averaged class error percentage.

avgerr <- function(x) 
	cat(mean(c(x[1,2], x[2,1]) / apply(x, 1, sum))) 
avgerr(table(crs$pr, crs$dataset[crs$sample, c(crs$input, crs$target)]$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

#============================================================
# Rattle timestamp: 2015-07-29 19:41:51 x86_64-pc-linux-gnu 

# Evaluate model performance. 

# Generate an Error Matrix for the Decision Tree model.

# Obtain the response from the Decision Tree model.

crs$pr <- predict(crs$rpart, newdata=crs$dataset[crs$validate, c(crs$input, crs$target)], type="class")

# Generate the confusion matrix showing counts.

table(crs$dataset[crs$validate, c(crs$input, crs$target)]$RainTomorrow, crs$pr,
        dnn=c("Actual", "Predicted"))

# Generate the confusion matrix showing proportions.

pcme <- function(actual, cl)
{
  x <- table(actual, cl)
  tbl <- cbind(round(x/length(actual), 2),
               Error=round(c(x[1,2]/sum(x[1,]),
                             x[2,1]/sum(x[2,])), 2))
  names(attr(tbl, "dimnames")) <- c("Actual", "Predicted")
  return(tbl)
};
pcme(crs$dataset[crs$validate, c(crs$input, crs$target)]$RainTomorrow, crs$pr)

# Calculate the overall error percentage.

overall <- function(x)
{
  if (nrow(x) == 2) 
    cat((x[1,2] + x[2,1]) / sum(x)) 
  else
    cat(1 - (x[1,rownames(x)]) / sum(x))
} 
overall(table(crs$pr, crs$dataset[crs$validate, c(crs$input, crs$target)]$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

# Calculate the averaged class error percentage.

avgerr <- function(x) 
	cat(mean(c(x[1,2], x[2,1]) / apply(x, 1, sum))) 
avgerr(table(crs$pr, crs$dataset[crs$validate, c(crs$input, crs$target)]$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

#============================================================
# Rattle timestamp: 2015-07-29 19:42:08 x86_64-pc-linux-gnu 

# Evaluate model performance. 

# Generate an Error Matrix for the Decision Tree model.

# Obtain the response from the Decision Tree model.

crs$pr <- predict(crs$rpart, newdata=crs$dataset, type="class")

# Generate the confusion matrix showing counts.

table(crs$dataset$RainTomorrow, crs$pr,
        dnn=c("Actual", "Predicted"))

# Generate the confusion matrix showing proportions.

pcme <- function(actual, cl)
{
  x <- table(actual, cl)
  tbl <- cbind(round(x/length(actual), 2),
               Error=round(c(x[1,2]/sum(x[1,]),
                             x[2,1]/sum(x[2,])), 2))
  names(attr(tbl, "dimnames")) <- c("Actual", "Predicted")
  return(tbl)
};
pcme(crs$dataset$RainTomorrow, crs$pr)

# Calculate the overall error percentage.

overall <- function(x)
{
  if (nrow(x) == 2) 
    cat((x[1,2] + x[2,1]) / sum(x)) 
  else
    cat(1 - (x[1,rownames(x)]) / sum(x))
} 
overall(table(crs$pr, crs$dataset$RainTomorrow,  
        dnn=c("Predicted", "Actual")))

# Calculate the averaged class error percentage.

avgerr <- function(x) 
	cat(mean(c(x[1,2], x[2,1]) / apply(x, 1, sum))) 
avgerr(table(crs$pr, crs$dataset$RainTomorrow,  
        dnn=c("Predicted", "Actual")))
