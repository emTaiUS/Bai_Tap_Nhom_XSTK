##2.31
#a)
P_a=6/36 #Co 6 truong hop 
P_b=11/36 # Doi : 36-25 truong hop
P_c=18/36 # Co 18 truong hop


#b)
n=20000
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

if (P_A_hop_B-(P_A+P_B-P_A_giao_B)<10e-3+7){
  cat("Cong thuc cong dung va P_A_hop_B la :",P_A_hop_B)
} else{
  cat("Cong thuc sai")
}






