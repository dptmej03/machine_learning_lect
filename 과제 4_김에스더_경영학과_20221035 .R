### Data Load
Data <- read.csv("C:/Users/User/Downloads/Data_sample.csv")
colnames(Data) <- c('Status', '안전성', '유동성')

Data
dim(Data) #데이터 행 열 수 확인
names(Data) #열 이름
table(Data$Status)

### LDA
install.packages('MASS')
library(MASS)

result.lda <- lda(Status~., data=Data)
result.lda

#판별 점수 시각화화
predict(result.lda)$x
boxplot(split(predict(result.lda)$x, Data[,1]))

predict(result.lda)$class
table(predict(result.lda)$class, Data$Status)

#______________________________svm____________________________
install.packages('kernlab')
install.packages('mlbench')
library(kernlab)
library(mlbench)

X <- as.matrix(Data[,-1])
Y <- as.factor(Data[,1])

### 선형 SVM
result.svm <- ksvm(x=X, y=Y, 
                   type='C-svc',  
                   kernel='vanilladot',  #선형 kernel
                   C=1)
result.svm #모델 요약
predict(result.svm) #예측 결과 
table(predict(result.svm), Y) #혼동행렬

### 비선형 SVM
result.svm <- ksvm(x=X, y=Y, type='C-svc', kernel='rbfdot')
result.svm
table(predict(result.svm), Y)
