#HuynhTrinhChiTai_25120431
#NguyenMinhQuyen_25120427
#CaoBaNhut_25120406


##2.31
#a)
set.seed(2026)
P_a=6/36 #Co 6 truong hop 
P_b=11/36 # Doi : 36-25 truong hop
P_c=18/36 # Co 18 truong hop


#b)
n=100000
PhepThu = function(){
  sample(c(1:6),size=2,replace=TRUE)
}

A = function(){
  res=PhepThu()
  sum(res)==7
}

B = function(){
  res=PhepThu()
  res[1]==6|res[2]==6 
}

C = function(){
  res=PhepThu()
  sum(res)%%2==0
}

P_A=mean(replicate(n,A()))
P_B=mean(replicate(n,B()))
P_C=mean(replicate(n,C()))

cat("ket qua cua ly thuyet va thuc nghiem la giong nhau :",P_A,P_B,P_C)

#c)

A_hop_B = function() {
  res = PhepThu()
  sum(res)==7|res[1]==6|res[2]==6
}

A_giao_B = function() {
  res = PhepThu()
  sum(res)==7&(res[1]==6|res[2]==6)
}

A_hieu = function (){
  !A()
}

P_A_hop_B = mean(replicate(n,A_hop_B()))
P_A_giao_B = mean(replicate(n,A_giao_B()))
P_A_hieu = mean(replicate(n,A_hieu()))

P_A_giao_B

if (P_A_hop_B-(P_A+P_B-P_A_giao_B)<10e-4){
  cat("Cong thuc cong dung va P_A_hop_B la :",P_A_hop_B)
} else{
  cat("Cong thuc sai")
}


#d)

A_giao_C = function(){
  res=PhepThu()
  sum(res)==7 & sum(res)%%2==0
}

P_A_giao_C = mean(replicate(n,A_giao_C()))

P_A_DK_C=P_A_giao_C/P_C

P_A_DK_C

###2.32

A2_C2= function (){
  res=PhepThu()
  (res[1]==6| res[2]==6) & sum(res)>=9
}

C2= function () {
  res=PhepThu()
  sum(res)>=9
}

PA2_C2 = mean(replicate(n,A2_C2()))
PC2=mean(replicate(n,C2()))

PA2_DK_C2 =PA2_C2/PC2


PA_DK_C = 7/10   # ly thuyet
sai_so = abs(PA2_DK_C2 - PA_DK_C)

cat("Ly thuyet:", PA_DK_C, "\nMo phong:", PA2_DK_C2, "\nSai so tuyet doi:", sai_so, "\n")



###2.33
PhepThu3 = function(){
  sample(c(rep("D",6),rep("X",4)),size=3,replace=FALSE)
}

A3_B3= function (){
  res=PhepThu3()
  res[1]=="D" & sum(res =="D")==2
}
B3= function () {
  res=PhepThu3()
  res[1]=="D"
}

PA3_B3 = mean(replicate(n,A3_B3()))
PB3=mean(replicate(n,B3()))

PA3_DK_B3 =PA3_B3/PB3


PA_DK_B = 5/9   # ly thuyet
sai_so3 = abs(PA3_DK_B3 - PA_DK_B)

cat("Ly thuyet:", PA_DK_B, "\nMo phong:", PA3_DK_B3, "\nSai so tuyet doi:", sai_so3, "\n")

### 2.34
PhepThu4 = function(Dong_Xu){
  if (Dong_Xu ==1 ){
    sample(c("Xap","Ngua"),5,TRUE,prob=c(0.5,0.5))
  }else if (Dong_Xu == 2 ){
    sample(c("Xap","Ngua"),5,TRUE,prob=c(0.6,0.4))
  }else{
    sample(c("Xap","Ngua"),5,TRUE,prob=c(0.8,0.2))
  }
}

A = function (Xu){
  res=PhepThu4(Xu)
  sum(res=="Ngua")==4
}

P_A1=mean(replicate(n,A(1)))
P_A2=mean(replicate(n,A(2)))
P_A3=mean(replicate(n,A(3)))

P_A_total=P_A1+P_A2+P_A3
P_res=P_A3/P_A_total

P_LT = 128/4789   # ly thuyet
sai_so4 = abs(P_LT - P_res)

cat("Ly thuyet:", P_LT, "\nMo phong:", P_res, "\nSai so tuyet doi:", sai_so4, "\n")


###2.35
#a)
p = 0.03
m = 10
P_LT = 1 - (1 - p)^m


##b)

A = function() {
  hong = runif(m) < p
  any(hong)
}

P_mp = mean(replicate(n, A()))

sai_so = abs(P_mp - P_LT)

cat("Ly thuyet:", P_LT, "\nMo phong:", P_mp, "\nSai so tuyet doi:", sai_so, "\n")

#c)
p = 0.001
P_LT = 1 - (1 - p)^m
P_Pois = 1 - exp(-m * p)
P_mp = mean(rbinom(n, m, p) >= 1)

cat("Ly thuyet:", P_LT, "\nPoisson:", P_Pois, "\nMo phong:", P_mp, "\n")

###2.36
k = 30     
m = 365
n = 1e5

A = function() {
  ngay_sinh = sample(1:m, k, replace = TRUE)
  max(table(ngay_sinh)) >= 3
}

P_mp = mean(replicate(n, A()))

cat("Mo phong P(A):", P_mp, "\n")


# ################ PHẦN 2: bai_3_11_3_16 ################
# Bai 3.3
# P(X = 1:5) = (0.1, 0.2, 0.4, 0.2, 0.1).

# Bai 3.11:
p = c(0.1, 0.2, 0.4, 0.2, 0.1)
x_value = 1:5

sum(p)

set.seed(123)
x = sample(x_value, size = 100, replace = TRUE, prob = p)
x

# Bai 3.12:
count = table(factor(x, levels = x_value))
tan_suat = count / 100
tan_suat

# Bai 3.13:
barplot(tan_suat, main = "Phân phối thực nghiệm", xlab = "x", ylab = "Tần suất", col = "skyblue")

# Bai 3.14:
f <- function(x) {
  3 * x^2
}


xs <- seq(0, 1, by = 0.01)
all(f(xs) >= 0)  


integrate(f, lower = 0, upper = 1)  

# Bai 3.15:
probability_3_15 = integrate(function(x) 3 * x^2, lower = 0.2, upper = 0.6)$value
probability_3_15 

# Bai 3.16:

p = 0.5
phan_vi = p^(1/3)
phan_vi 
# ################ PHẦN 3: bai_3_17_3_22 ################
# Bai 3.17
x = 1:7
p = c(0.10, 0.12, 0.15, 0.08, 0.20, 0.25, 0.10)
tichluy = cumsum(p)
bang = data.frame(x,p,tichluy)
bang
F = stepfun(x,c(0,tichluy))
plot(F,main="Hàm phân phối",xlab="x",ylab="F(x)")

# Bai 3.18
f = function(x) ifelse(x >= 2 & x <= 4,1/2,0)
xacsuat = integrate(f,3,4)$value
xacsuat

# Bai 3.19
set.seed(123)
mau = runif(1000,min=2,max=4)
hist(mau,main="Mẫu từ U(2, 4)",xlab="x")

# Bai 3.20
# Tren [0, 1], x va 1-x deu khong am nen g(x) >= 0.
g = function(x) ifelse(x >= 0 & x <= 1,6*x*(1-x),0)
dientich = integrate(g,0,1)$value
dientich

# Bai 3.21
phanvi = x[which(tichluy >= 0.25)[1]]
phanvi

# Bai 3.22
set.seed(123)
nhom = c("A","B","C")
mau = sample(nhom,size=100,replace=TRUE,prob=c(0.2,0.5,0.3))
tansuat = table(factor(mau,levels=nhom))/100
tansuat
barplot(tansuat,main="Tần suất",ylab="Tần suất")
