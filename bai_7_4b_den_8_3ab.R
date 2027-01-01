# Đặt thư mục làm việc là thư mục chứa tệp R này và thư mục Data.
# Trong RStudio có thể chọn Session > Set Working Directory > To Source File Location.

# Bài 7.4b ---------------------------------------------------------------
d = read.csv("Data/data32.csv")
x = d$KHTN
n = length(x)
f = sum(x > 5)

# alpha là mức ý nghĩa. Độ tin cậy bằng 1 - alpha.
ci.prop = function(f, n, alpha) {
  p = f / n
  z = qnorm(1 - alpha / 2)
  e = z * sqrt(p * (1 - p) / n)
  c(p - e, p + e)
}

cat("\nBài 7.4b\n")
cat("Số sinh viên tự học trên 5 giờ mỗi ngày:", f, "/", n, "\n")
cat("Tỷ lệ mẫu:", round(100 * f / n, 2), "%\n")
cat("Khoảng tin cậy 90%:", round(100 * ci.prop(f, n, 0.10), 2), "%\n")
cat("Khoảng tin cậy 95%:", round(100 * ci.prop(f, n, 0.05), 2), "%\n")
cat("Khoảng tin cậy 99%:", round(100 * ci.prop(f, n, 0.01), 2), "%\n")

# Bài 8.1a --------------------------------------------------------------
d = read.csv("Data/profit.csv")
x = d$profit

hist(x, main = "Doanh số bán hàng của siêu thị",
     xlab = "Doanh số (triệu đồng/ngày)", ylab = "Số ngày",
     col = "lightblue")

# Nhận xét: Histogram có một đỉnh ở khoảng 55–60 triệu đồng.
# Tần số giảm dần về hai phía. Dữ liệu có hình dạng gần phân phối chuẩn.

# Bài 8.1b --------------------------------------------------------------
y = x[x > 65]
n = length(y)
m = mean(y)
e = qt(0.995, df = n - 1) * sd(y) / sqrt(n)
ci = c(m - e, m + e)

cat("\nBài 8.1b\n")
cat("Số ngày bán đắt hàng:", n, "\n")
cat("Khoảng tin cậy 99%:", round(ci, 2), "triệu đồng/ngày\n")

# Bài 8.1c --------------------------------------------------------------
# H0: mu = 60. H1: mu > 60.
kq = t.test(x, mu = 60, alternative = "greater", conf.level = 0.99)

cat("\nBài 8.1c\n")
print(kq)
# p-value = 0.9699 > 0.01. Chưa đủ bằng chứng kết luận doanh số trung bình tăng.

# Bài 8.2a --------------------------------------------------------------
diem = 5:10
ts = c(5, 10, 15, 20, 12, 8)

# Lặp mỗi mức điểm theo tần số tương ứng để có điểm của 70 học viên.
x = rep(diem, times = ts)
cat("\nBài 8.2a\n")
stem(x)

# H0: mu = 8. H1: mu khác 8.
kq = t.test(x, mu = 8, alternative = "two.sided")
print(kq)
# p-value = 0.06636 > 0.05. Chưa đủ bằng chứng kết luận điểm trung bình khác 8.

# Bài 8.2b --------------------------------------------------------------
# H0: mu = mu0. H1: mu > mu0.
test.geq.oneside = function(x, mu0, alpha) {
  n = length(x)
  t = (mean(x) - mu0) / (sd(x) / sqrt(n))
  p = pt(t, df = n - 1, lower.tail = FALSE)

  cat("t =", t, "\n")
  cat("p-value =", p, "\n")
  if (p < alpha) {
    cat("Bác bỏ H0. Có bằng chứng điểm trung bình lớn hơn", mu0, "\n")
  } else {
    cat("Chưa đủ bằng chứng điểm trung bình lớn hơn", mu0, "\n")
  }
}

cat("\nBài 8.2b\n")
test.geq.oneside(x, 8, 0.05)

# Bài 8.2c --------------------------------------------------------------
# H0: mu = mu0. H1: mu < mu0.
test.leq.oneside = function(x, mu0, alpha) {
  n = length(x)
  t = (mean(x) - mu0) / (sd(x) / sqrt(n))
  p = pt(t, df = n - 1)

  cat("t =", t, "\n")
  cat("p-value =", p, "\n")
  if (p < alpha) {
    cat("Bác bỏ H0. Có bằng chứng điểm trung bình nhỏ hơn", mu0, "\n")
  } else {
    cat("Chưa đủ bằng chứng điểm trung bình nhỏ hơn", mu0, "\n")
  }
}

cat("\nBài 8.2c\n")
test.leq.oneside(x, 8, 0.05)

# Bài 8.3a --------------------------------------------------------------
# Chọn H0: p = 0.60 và H1: p > 0.60.
# Hội đồng chỉ đổi thang điểm khi có bằng chứng tỷ lệ đồng ý trên 60%.
# Vì vậy dùng kiểm định một phía bên phải.

# Bài 8.3b --------------------------------------------------------------
load("Data/data04.rda")
n = length(survey)
f = sum(survey == 1)
kq = prop.test(f, n, p = 0.60, alternative = "greater")

cat("\nBài 8.3b\n")
cat("Số giảng viên đồng ý:", f, "/", n, "\n")
print(kq)
# p-value = 0.0262 < 0.05 nên bác bỏ H0.
# Có bằng chứng tỷ lệ đồng ý trên 60%. Hội đồng nên đổi sang thang điểm 4.
