### Data Load
Data <- read.csv("C:/Users/User/Downloads/Data_sample.csv")
colnames(Data) <- c('Status', '안전성', '유동성')

Data
dim(Data) #데이터 행 열 수 확인
names(Data) #열 이름
table(Data$Status)

### 로지스틱 회귀 모델 적합
glm(Status~. , data=Data, family='binomial')
result.glm <- glm(Status~. , data=Data, family='binomial')
summary(result.glm)

### 예측값 확인인
predict(result.glm) #결과가 로짓값 형태를 취한 값 반환
#자체는 로짓값 이거 자체 확률 아님

### 확률 변환 및 분류 결과
sigmoid <- function(x) {1/(1+exp(-x))}
round(cbind(predict(result.glm), sigmoid(predict(result.glm)), Data[,1]), 3)
boxplot(split(sigmoid(predict(result.glm)), Data[,1]))
table(x=round(sigmoid(predict(result.glm)),0), y=Data[,1])

