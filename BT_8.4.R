# Dữ liệu cần hai cột Truong và Gio
dl = read.csv("times.csv")
stopifnot(all(c("Truong", "Gio") %in% names(dl)))

gio = dl$Gio[!is.na(dl$Truong) & dl$Truong == "Khoa học Tự nhiên"]
gio = gio[!is.na(gio)]
n = length(gio)
f = sum(gio > 5)
stopifnot(n > 0)

# Bai 8.4a
kq = binom.test(f, n, p = 0.5)
cat("Câu a - p-value =", kq$p.value, "\n")
if (kq$p.value <= 0.05) {
  cat("Bác bỏ H0\n")
} else {
  cat("Chưa đủ bằng chứng để bác bỏ H0\n")
}

# Bai 8.4b
proptest.geq = function(f, n, p0, alpha) {
  pvalue = pbinom(f - 1, n, p0, lower.tail = FALSE)
  ketluan = if (pvalue <= alpha) "Bác bỏ H0" else "Chưa đủ bằng chứng để bác bỏ H0"
  list(p.value = pvalue, ketluan = ketluan)
}

# Bai 8.4c
proptest.leq = function(f, n, p0, alpha) {
  pvalue = pbinom(f, n, p0)
  ketluan = if (pvalue <= alpha) "Bác bỏ H0" else "Chưa đủ bằng chứng để bác bỏ H0"
  list(p.value = pvalue, ketluan = ketluan)
}

print(proptest.geq(f, n, 0.5, 0.05))
print(proptest.leq(f, n, 0.5, 0.05))
