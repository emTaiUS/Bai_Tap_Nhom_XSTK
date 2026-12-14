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
PA2_DK_C2 

