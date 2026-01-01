### 회귀
#선형회귀___________________________________
a <- read.csv("C:/Users/User/Downloads/Xt_Yt_sample.csv")
plot(a$Xt, a$Yt)
#완전한 선형은 아님

result <- lm(a$Xt ~ a$Yt)
summary(result)

#시각화화
abline(h=0) #수평선선
abline(v=0, lty=2, col=2) #수직선 
abline(a = -0.01, b=1,  lty=3, col=4)
abline(coef(result))

### 최소제곱법 _____________________________
# 성질1_잔차들의 합은 0이다
UT <- resid(result)
sum(UT)

# 성질2_예측값과 잔차의 곱의 합은 0이다
sum(UT * a$Xt)

#성질3_독립변수 값과 잔차의 곱의 합은 0이다
coef(result)
sum((coef(result)[1] + coef(result)[2] * a$Xt) * UT)

#모델 피팅 결과를 통한 잔차의 성질 
sum(predict(result)*UT)

#최대우도추정법_______________________________
plot(UT)
abline(h=0, lty=3)

plot(UT, type='h')
abline(h=0)

hist(UT)

qqnorm(UT) 
#y=x 근처로 가면 이론적 분포에 잘 따른다다
qqline(UT)

#정규성 검정
shapiro.test(UT)

#결정계수와 상관계수______________________
summary(result)$r.squared
cor(a$Xt, a$Yt)

### 회귀모델의 한계 _ 분류 문제 응용 ______-
Data <- read.csv("C:/Users/User/Downloads/Data_sample.csv")
View(Data)
colnames(Data) <- c('Status', '안전성', '유동성')
Data

Data
dim(Data) #데이터 행 열 수 확인
names(Data) #열 이름
table(Data$Status) #빈도 표 확인 

#수치형 독립변수와 이진형 종속변수의 회귀 
lm(Status ~ data[,2], data=Data) 
#status(이진변수) 와 안전성(수치형)과의 획귀분석 
result.lm1 <- lm(Status ~ data[,2], data=Data)
summary(result.lm1)

#이진형 독립변수와 이진형 종속변수의 회귀 
predict(result.lm1)
round(predict(result.lm1), 0) 
table(x = round(predict(result.lm1), 0), y=Data[,1]) #혼동행렬

plot(x=Data[,2], y=Data[,1], 
     xlab=names(Data)[2], ylab = names(Data)[1])
abline(coef(result.lm1))
#피팅이 잘 안됨 : 수치형을 0,1 로 분리하려고 해서 생기는 문제 

#모든 독립변수를 사용하는 다중 회귀모형
result.lm <- lm(Status ~ ., data=Data)
summary(result.lm)
table(x= round(predict(result.lm), 0), y = Data[,1]) 

boxplot(split(predict(result.lm),Data[,1]))
abline(h=0.5, lty=3)
summary(predict(result.lm))