#데이터
df1 <- data.frame(id = 1:6, age=c(25, NA, 30, 28, NA, 35),
                  score=c(80, 75, NA, 90, 85, NA))
df1
## 삭제 ___________________________________________________
#결측치가 존재하는 행 확인 
colSums(is.na(df1))

#결측치 포함 행 삭제_na.omit
df1_deleted <- na.omit(df1)
df1_deleted

## 대체 ___________________________________________________
#age 열 결측치 평균값으로 대체
mean_age <- mean(df1$age, na.rm = TRUE)
df1$age[is.na(df1$age)] <- mean_age
df1

#score 변수와 결측치 중앙값으로 대체 
median_score <- median(df1$score, na.rm=TRUE)
df1$score[is.na(df1$score)] <- median_score
df1

#범주형 gender 변수 최빈값으로 대체 
df2 <- data.frame(id= 1:5, gender=c('M', "F", NA, 'M', NA))
table(df2$gender)
mode_gender <- 'M'
df2$gender[is.na(df2$gender)] <- mode_gender
table(df2$gender)
df2

## 탐지 ___________________________________________________________-
x <- c(10, 12, 11, 13, 12, 100)
#데이터 확인 
boxplot(x)
plot(x)

#IQR 탐지 
Q1 <- quantile(x, 0.25)
Q3 <- quantile(x, 0.75)
IQR <- Q3-Q1

lower <- Q1 - 1.5*IQR
upper <- Q3 + 1.5*IQR

outliers_iqr <- x[x < lower | x > upper]
outliers_iqr

#처리 ______________________________-
#1) 극단값 제거거
x_removed <- x[x >= lower & x <= upper]
x_removed

#2) 극단값 조정 (상한/하한으로 대체)
x_capped <- x
x_capped[x_capped > upper] <- upper
x_capped

#3) 로그 변환으로 스케일 조정 
x_log <- log(x)
x_log

#최소-최대 정규화 & Z-점수 표준화 ________________
#데이터 
x <- c(10, 20, 30, 40, 50)

#1) 최대-최소 정규화 
min_x <- min(x)
max_x <- max(x)

x_minmax <- (x - min_x) / (max_x - min_x)
x_minmax

#2) z-점수 표준화 
scale(x)

#범주형 데이터 인코딩______________
df <- data.frame(id=1:5, color=c('red', 'blue', 'green', 'blue', 'red'))
df

#1) 라벨 인코딩
df$color_label <- as.numeric(factor(df$color))
df

#2) 원핫인코딩 
#install.packages('caret')
library(caret)

dummy <- dummyVars('~ color', data=df)
df_encoded <- data.frame(predict(dummy, newdata=df))
df_encoded                    

#차원축소_________________________________________
data <- iris[, 1:4]
pca_result <- prcomp(data, scale=TRUE)
summary(pca_result)
