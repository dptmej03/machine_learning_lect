#백터 생성 
v1 <- c(1,2,3)
v2 <- c(4,5,6)

#벡터 연산 
v_sum <- v1 + v2
v_dot <- sum(v1*v2)

v_sum
v_dot

#행렬 생성 및 연산
A <- matrix(1:9, nrow=3, byrow=T)
B <- matrix(9:1, nrow=3, byrow=T)
C <- A %*% B #행렬 곱셈
D <- A*B #단순곱셈

A
B
C
D

#__________센터링 & 표준화______________________________________-
# 샘플 데이터
data <- c(10, 12, 15, 20, 25)

#제로 센터링 
data_cent <- data - mean(data)
data_cent

#표준화 
data_st <- scale(data)
data_st

#_______________벡터 투영________________________
a <- c(2, 3)
b <- c(1, 0)
a
b

proj <- (sum(a*b)/sum(b*b))*b #내적과 스칼라 값을 통해 a를 b방향으로 투영
proj

#_______________미분과 차분____________________________
#1. 단일 변수 함수와 미분
f <- function(x) x^2
df <- function(x) 2*x

# 특정 지점에서 값 비교
x <- 3
cat('f(x) = ', f(x), "\n")
cat("f`(x) = ", df(x), "\n")

# 1-1 미분 패키지 활용
#install.packages('numDeriv')
library(numDeriv)
f <- function(x) x^2
grad(f, 3)

#2 : 수치미분으로 근사값 _ 알지 못할때
num_diff_forward <- function(f, x, h=1e-6) {
  (f(x+h)-f(x))/h #전진차분
}
#h는 스탭사이즈_넘어가는 사이즈 

f <- function(x) x^2

for(x in c(-2, -1, 0, 1, 2)) {
  df <- num_diff_forward(f, x)
  cat('x=', x, 'f`(x)=', df, "\n")
}

#________최적화___________________________
f <- function(x) x^2
df <- function(x) 2*x

x <- 5 #초기 시작점 
alpha = 0.1 #학습률 : 기울이게 얼마나 크게 반응하는가 
for (i in 1:10) {
  x <- x-alpha * df(x)
  cat(i, ": x =", x, "f(x)=", f(x), '\n')
}

#_________확률분포 실습(베르누이, 가우시안)_______________
#베르누이 분포 
ber <- rbinom(10000, size=1, prob=0.3)
#1000번 뽑음, 1이 나올 확률 0.3, 0 나올 확률 0.7
table(ber) / length(ber)

#가우시안(정규분포)
nor <- rnorm(1000, mean=0, sd=1) #평균0, 표편1인 정규분포 1000개 표본 
hist(nor, breaks=30)
