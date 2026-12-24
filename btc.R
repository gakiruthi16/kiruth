############################
# SECTION A – Q1
############################

# 1. Import CSV & Excel + Missing Values
data1 <- read.csv("BTC_clean.csv")

library(readxl)
data2 <- read_excel("data.xlsx")

colSums(is.na(data1))
data1$marks[is.na(data1$marks)] <- mean(data1$marks, na.rm = TRUE)

# 2. Vectorized Function – Compound Interest
ci <- function(p, r, t) {
  p * (1 + r/100)^t
}
ci(1000, 5, 2)

# 3. Vectors, seq, rep, logical indexing, factor
v1 <- rep(1:3, times = 2)
v2 <- seq(10, 50, by = 10)
v3 <- v2[v2 > 20]

f <- factor(c("Low","Medium","High","Low"),
            levels = c("Low","Medium","High"),
            ordered = TRUE)

# 4. Data Frames, Join, Aggregate
emp <- data.frame(id=1:3, name=c("A","B","C"), dept_id=c(1,2,1))
dept <- data.frame(dept_id=1:2, dept=c("HR","IT"))

merge_data <- merge(emp, dept, by="dept_id")
aggregate(id ~ dept, data=merge_data, FUN=length)

# 5. Basic EDA
summary(iris)
cor(iris[,1:4])
plot(iris$Sepal.Length, iris$Petal.Length)

# 6. Function & Closure
make_adder <- function(x) {
  function(y) {
    x + y
  }
}
add5 <- make_adder(5)
add5(10)

# 7. Lists, Tables, Factors
lst <- list(name="Anand", marks=c(80,90,85))
tbl <- table(c("A","B","A","C","B","A"))
fac <- factor(c("Yes","No","Yes"))

# 8. Mathematical Simulation
x <- runif(100, 0, 1)
y <- x^2 + 2*x + 1
mean(y)

# 9. Text Data Cleaning
text <- c(" R is good ", "R is GREAT", " r is useful ")
clean <- tolower(trimws(text))
table(clean)

# 10. Publication Quality Plot
png("plot.png")
plot(iris$Sepal.Length, iris$Sepal.Width,
     main="Sepal Plot",
     xlab="Length",
     ylab="Width",
     pch=19)
dev.off()


############################
# SECTION B – Q2
############################

# 1. Multiple Linear Regression
model <- lm(mpg ~ wt + hp, data = mtcars)
summary(model)
plot(model)

# 2. Feature Selection
full <- lm(mpg ~ ., data = mtcars)
step(full)

# 3. K-Means Clustering + Elbow
data_scaled <- scale(iris[,1:4])
wss <- sapply(1:5, function(k) kmeans(data_scaled, k)$tot.withinss)
plot(1:5, wss, type="b")

kmeans(data_scaled, 3)

# 4. Polynomial Regression
model1 <- lm(mpg ~ wt, data=mtcars)
model2 <- lm(mpg ~ poly(wt,2), data=mtcars)
summary(model1)
summary(model2)

# 5. Time Series Decomposition
ts_data <- ts(AirPassengers, frequency=12)
decomp <- decompose(ts_data)
plot(decomp)

# 6. Logistic Regression
data <- mtcars
data$am <- as.factor(data$am)

log_model <- glm(am ~ wt + hp, data=data, family=binomial)
summary(log_model)

# 7. Non-linear Regression
x <- 1:10
y <- 5 * exp(0.3 * x)

nls_model <- nls(y ~ a * exp(b * x),
                 start=list(a=1, b=0.1))
summary(nls_model)

# 8. ACF & PACF
acf(AirPassengers)
pacf(AirPassengers)

# 9. Parallel Computing
library(parallel)

cl <- makeCluster(2)
parLapply(cl, 1:5, function(x) x^2)
stopCluster(cl)

# 10. Clustering Interpretation
km <- kmeans(iris[,1:4], 3)
table(km$cluster, iris$Species)
