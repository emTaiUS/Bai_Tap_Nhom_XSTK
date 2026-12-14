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
