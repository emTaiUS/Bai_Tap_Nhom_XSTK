## Bài 7.3
## a)
data31 = read.csv("data31.csv")
head(data31)

## b)
ci.mean = function(x, alpha) {
  n = length(x)
  if (n > 30) {
    q = qnorm(1 - alpha/2)
  } else {
    q = qt(1 - alpha/2, df = n-1)
  }
  return(c(mean(x) - q*sd(x)/sqrt(n), mean(x) + q*sd(x)/sqrt(n)))
}

DoanhSo = data31$profit

CI95 = ci.mean(DoanhSo, 0.05)
cat("KTC 95% : [", CI95[1], ",", CI95[2], "]\n")

CI99 = ci.mean(DoanhSo, 0.01)
cat("KTC 99% : [", CI99[1], ",", CI99[2], "]\n")

## Bài 7.4
## a)
data32 = read.csv("data32.csv")
ThoiGian = data32$KHTN
CI = ci.mean(ThoiGian, 0.05)
cat("KTC 95% : [", CI[1], ",", CI[2], "]\n")

