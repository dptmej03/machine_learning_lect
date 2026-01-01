### package download
install.packages('nnet')
library(nnet) #순전파 단일 은닉층 가진 신경망 패키지

### data load
Data <- read.csv("C:/Users/User/Downloads/Data_sample.csv")
colnames(Data) <- c('Status', '안전성', '유동성')

### model
set.seed(1000)
result.nnet <- nnet(as.factor(Status)~., data=Data, size=4)

### 반복 횟수 조정 maxit_최대 학습 반복 횟수 epoch
set.seed(1000)
result.nnet <- nnet(as.factor(Status)~., data=Data, size=4, maxit=500)
predict(result.nnet)
table(round(predict(result.nnet)), Data[,1])


### 다양한 학습 조건 비교
set.seed(5000)
result.nnet <- nnet(as.factor(Status)~., data=Data, size=4, maxit=500)
table(round(predict(result.nnet)), Y)

set.seed(90)
result.nnet <- nnet(as.factor(Status)~., data=Data, size=4, maxit=5000)
table(round(predict(result.nnet)), Y)
