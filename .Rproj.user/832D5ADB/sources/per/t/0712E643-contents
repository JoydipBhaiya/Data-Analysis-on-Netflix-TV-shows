mydata <- read.csv("Netflix Dataset.csv", header = TRUE, sep = ",", stringsAsFactors = FALSE)
head(mydata)
str(mydata)
mydata
View(mydata)
summary(mydata)
colSums(is.na(mydata))
colSums(is.na(mydata) | mydata == "")
mydata[mydata == ""] <- NA
colSums(is.na(mydata))
mydata <- na.omit(mydata)
colSums(is.na(mydata))
sum(duplicated(mydata))
mydata <- mydata[!duplicated(mydata), ]
str(mydata)
summary(mydata)
mydata$Category
mydata[1:10, ]
subset(mydata, Category == "Movie")
subset(mydata, Category == "TV Show")
subset(mydata, Country == "United States")
subset(mydata, Rating == "")
subset(mydata, Director == "")
subset(mydata, Duration == "")
mydata$Category <- as.factor(mydata$Category)
mydata$Rating <- as.factor(mydata$Rating)
mydata$Country <- as.factor(mydata$Country)
mydata$Type <- as.factor(mydata$Type)
str(mydata)
mydata$Category_Num <- ifelse(mydata$Category == "Movie", 1, 0)
mydata$Release_Date <- as.character(mydata$Release_Date)

mydata$Release_Year <- as.numeric(substr(
  mydata$Release_Date,
  nchar(mydata$Release_Date) - 3,
  nchar(mydata$Release_Date)
))
summary(mydata$Release_Year)
mydata <- mydata[!is.na(mydata$Release_Year), ]
summary(mydata$Release_Year)
mydata$Year_Group <- ifelse(mydata$Release_Year < 2000, "Old", "Recent")
mydata$Year_Group <- as.factor(mydata$Year_Group)
min_year <- min(mydata$Release_Year)
max_year <- max(mydata$Release_Year)
mydata$Release_Year_Normalized <- (mydata$Release_Year - min_year) / (max_year - min_year)
boxplot(mydata$Release_Year)
Q1 <- quantile(mydata$Release_Year, 0.25)
Q3 <- quantile(mydata$Release_Year, 0.75)
IQR_value <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value

Q1
Q3
IQR_value
lower_bound
upper_bound
subset(mydata, Release_Year < lower_bound | Release_Year > upper_bound)
mydata <- subset(mydata, Release_Year >= lower_bound & Release_Year <= upper_bound)
summary(mydata$Release_Year)
mean(mydata$Release_Year)
median(mydata$Release_Year)
sd(mydata$Release_Year)
range(mydata$Release_Year)
var(mydata$Release_Year)
tapply(mydata$Release_Year, mydata$Category, mean)
tapply(mydata$Release_Year, mydata$Category, sd)
tapply(mydata$Release_Year, mydata$Category, var)
tapply(mydata$Release_Year, mydata$Category, range)
tapply(mydata$Release_Year, mydata$Category, IQR)
table(mydata$Category)
movie_data <- subset(mydata, Category == "Movie")
tv_data <- subset(mydata, Category == "TV Show")
nrow(movie_data)
nrow(tv_data)

set.seed(123)
movie_sample <- movie_data[sample(nrow(movie_data), nrow(tv_data)), ]
balanced_data <- rbind(movie_sample, tv_data)
table(balanced_data$Category)
set.seed(123)
sample_rows <- sample(1:nrow(balanced_data), 0.7 * nrow(balanced_data))
train_data <- balanced_data[sample_rows, ]
test_data <- balanced_data[-sample_rows, ]
nrow(train_data)
nrow(test_data)
barplot(table(mydata$Category))
hist(mydata$Release_Year)
boxplot(Release_Year ~ Category, data = mydata)
str(mydata)
summary(mydata)
View(mydata)
