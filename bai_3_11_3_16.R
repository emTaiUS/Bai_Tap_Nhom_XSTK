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