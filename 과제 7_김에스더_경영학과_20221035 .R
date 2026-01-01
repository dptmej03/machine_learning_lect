Data.all <- read.csv("C:/Users/User/Downloads/Data.all_sample.csv")
colnames(Data.all) <- c('status', '안정성', '유동성', '수익성', '지급능력', '효율성')
Data.all

### 데이터프레임 구조 확인 
dim(Data.all) #87  6
names(Data.all)
summary(Data.all[,-1]) #지급능력 변수가 매우 이상

### 추가된 지표의 변수 변환 (로그)
X1 <- Data.all[,5]
Z1 <- rep(NA, length(X1)) #동일한 길이의 빈 벡터 생성 (변환값 저장용)

for(i in 1:length(X1)){
  Z1[i] = 
    if(X1[i] > 0){log(1+X1[i])
      }else{-log(1-X1[i])}
}

Data5 <- Data.all
Data5[,5] <- Z1 #변화된 z1 값을 Data5의 5번째 열에 대체 
summary(Data5[,-1])  

### 선형 판별 분석 
library(MASS)
result.lda5 <- lda(status~., data=Data5)
result.lda5
boxplot(split(predict(result.lda5)$x, Data5[,1]))
table(predict(result.lda5)$class, Data5$status)

### svm 
library(kernlab)
library(mlbench)

X <- as.matrix(Data[,-1]) #행렬로 
Y <- as.factor(Data[,1]) #종속변수는 범주화해야함 

result.svm5.v <- ksvm(x=X, y=Y, type='C-svc', kernel='vanilladot', C=1) #선형
result.svm5.v
table(predict(result.svm5.v), Y)

result.svm5.r <- ksvm(x=X, y=Y, type='C-svc', kernel='rbfdot') #비선형형
result.svm5.r
table(predict(result.svm5.r), Y)

### 로지스틱 회귀
result.glm5 <- glm(status~., data=Data5, family='binomial')
summary(result.glm5)

xx <- round(sigmoid(predict(result.glm5))) #값이0 또는 1로 바뀜뀜
table(x=xx, y=Data5[,1])

### 모델 단순화 
result.step5 <- step(result.glm5, direction = 'backward')
summary(result.step5)
table(x=round(sigmoid(predict(result.step5))), y=Data5[,1])

### 신경망 
library(nnet)
set.seed(5000)

result.nnet5 <- nnet(as.factor(status)~., data=Data5, size=8)
result.nnet5
table(round(predict(result.nnet5)), Data5[,1])
library(kernlab)
library(mlbench)
library(MASS)
### 예측 정확도 평가 
D5 <- read.csv("C:/Users/User/Downloads/D5_sample.csv")
colnames(D5) <- c('status', '안정성', '유동성', '수익성', '지급능력', '효율성')
D5
dim(D5)
names(D5)
table(D5$status)
summary(D5[,-1])

# 선형 판별 분석
result.lda5
predict(result.lda5, newdata=D5)$class
table(predict(result.lda5, newdata=D5)$class, D5$status)


## 서포트 벡터 머신
result.svm5.v
result.svm5.r
XX <- as.matrix(D5[,-1])
predict(result.svm5.v, newdata = XX)
predict(result.svm5.r, newdata = XX)
table(predict(result.svm5.v, newdata = XX), D5$status)
table(predict(result.svm5.r, newdata = XX), D5$status)
D5

#로지스틱회귀모델
result.glm5
result.step5
table(round(sigmoid(predict(result.glm5, newdata=D5))), D5$status)
table(round(sigmoid(predict(result.step5, newdata=D5))), D5$status)

# 신경망
result.nnet5
predict(result.nnet5, newdata=D5)
table(round(predict(result.nnet5, newdata=D5)), D5$status)

# 데이터의 의미를 생각하는 예측평가
table(predict(result.lda5$class, Data5$status)) #틀린 코드
table(predict(result.lda5)$class, Data5$status)

# 예측정확도 평가 지표 도입
TABLE <- table(predict(result.lda5)$class, Data5$status)

#정확도
(TABLE[2,2]+TABLE[1,1]) / (TABLE[2,2]+TABLE[2,1]+TABLE[1,2]+TABLE[1,1])

#민감도
TABLE[2,2] / (TABLE[2,2]+TABLE[1,2])

#특이도
TABLE[1,1] / (TABLE[1,1]+TABLE[2,1])

#백월드 모델 단순화 회귀에서도 사요가능한가
#코드 안됨

#테스트로 모델 돌리고, 답과 비교하고 설명력 높니는 변수 조합알고난후 테스트해서 그때의 설명력과  RMSE

length(predict(result.svm5.v, newdata = XX))
length(D5$status)
D5
