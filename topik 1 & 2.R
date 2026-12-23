# =========================================================
# BAGIAN A: PROBLEM HAL. 26 (MODUL 1 - TUGAS AKHIR PRAKTIKUM)
# =========================================================

f_ta  <- function(x) cos(x) - x
df_ta <- function(x) -sin(x) - 1

bisection <- function(f, a, b, tol = 1e-6, max_iter = 100) {
  if (f(a) * f(b) > 0) stop("Interval tidak mengandung perubahan tanda.")
  hasil <- data.frame()
  for (i in 1:max_iter) {
    c <- (a + b) / 2
    fc <- f(c)
    err <- abs(b - a)
    hasil <- rbind(hasil, data.frame(iterasi = i, a = a, b = b, c = c, f_c = fc, error = err))
    if (err < tol || abs(fc) < tol) break
    if (f(a) * fc < 0) b <- c else a <- c
  }
  list(akar = c, iterasi = hasil)
}

newraph <- function(f, df, x0, tol = 1e-6, max_iter = 100) {
  hasil <- data.frame()
  x <- x0
  for (i in 1:max_iter) {
    fx <- f(x)
    dfx <- df(x)
    if (dfx == 0) stop("Turunan bernilai nol.")
    x_new <- x - fx / dfx
    err <- abs(x_new - x)
    hasil <- rbind(hasil, data.frame(iterasi = i, x_lama = x, f_x = fx, df_x = dfx, x_baru = x_new, error = err))
    x <- x_new
    if (err < tol) break
  }
  list(akar = x, iterasi = hasil)
}

secant <- function(f, x0, x1, tol = 1e-6, max_iter = 100) {
  hasil <- data.frame()
  for (i in 1:max_iter) {
    f0 <- f(x0)
    f1 <- f(x1)
    if (f1 - f0 == 0) stop("Penyebut bernilai nol.")
    x2 <- x1 - f1 * (x1 - x0) / (f1 - f0)
    err <- abs(x2 - x1)
    hasil <- rbind(hasil, data.frame(iterasi = i, x_sebelumnya = x0, x_sekarang = x1, x_baru = x2, error = err))
    x0 <- x1
    x1 <- x2
    if (err < tol) break
  }
  list(akar = x1, iterasi = hasil)
}

res_bis <- bisection(f_ta, 0, 1)
res_nr  <- newraph(f_ta, df_ta, 0.5)
res_sec <- secant(f_ta, 0, 1)

cat("=== TUGAS AKHIR: f(x) = cos(x) - x ===\n")
print(head(res_bis$iterasi, 3))
print(head(res_nr$iterasi, 3))
print(head(res_sec$iterasi, 3))

ringkasan_ta <- data.frame(
  metode = c("Bisection", "Newton-Raphson", "Secant"),
  akar = c(res_bis$akar, res_nr$akar, res_sec$akar),
  iterasi = c(nrow(res_bis$iterasi), nrow(res_nr$iterasi), nrow(res_sec$iterasi)),
  error_akhir = c(tail(res_bis$iterasi$error, 1), tail(res_nr$iterasi$error, 1), tail(res_sec$iterasi$error, 1))
)
print(ringkasan_ta)

# Grafik f(x) = cos(x) - x (base R)
grid_x <- seq(0, 1.5, length.out = 200)
plot(grid_x, f_ta(grid_x), type = "l", lwd = 2,
     main = "Grafik f(x) = cos(x) - x", xlab = "x", ylab = "f(x)")
abline(h = 0, lty = 2)

# =========================================================
# BAGIAN B: LATIHAN HAL. 14-15 (MODUL 2 - DERET & GALAT)
# =========================================================

exp_terms <- function(x, m) sum(sapply(0:(m - 1), function(k) x^k / factorial(k)))
true_e08 <- exp(0.8)
lat1 <- data.frame(
  suku = c(3, 5, 10),
  aproksimasi = sapply(c(3, 5, 10), function(m) exp_terms(0.8, m)),
  galat_absolut = sapply(c(3, 5, 10), function(m) abs(true_e08 - exp_terms(0.8, m)))
)
cat("\n=== LATIHAN 1: e^0.8 ===\n")
print(lat1)

sin_series <- function(x, n) {
  result <- 0
  for (k in 0:n) {
    pwr <- 2 * k + 1
    result <- result + (-1)^k * x^pwr / factorial(pwr)
  }
  result
}
approx_sin07 <- sin_series(0.7, 5)
cat("\n=== LATIHAN 2: sin(0.7) ===\n")
cat("Deret (n=5):", approx_sin07, "| sin(0.7):", sin(0.7), "| Galat:", abs(sin(0.7) - approx_sin07), "\n")

cos_series <- function(x, n) {
  result <- 0
  for (k in 0:n) {
    pwr <- 2 * k
    result <- result + (-1)^k * x^pwr / factorial(pwr)
  }
  result
}
true_cos05 <- cos(0.5)
n_cos <- 0
while (abs(true_cos05 - cos_series(0.5, n_cos)) >= 1e-6) n_cos <- n_cos + 1
cat("\n=== LATIHAN 3: cos(0.5) ===\n")
cat("Orde minimum n:", n_cos, "| Jumlah suku:", n_cos + 1, "| Nilai:", cos_series(0.5, n_cos), "\n")

exp_maclaurin_tol <- function(x, tol = 1e-6, max_iter = 100) {
  s <- 1
  term <- 1
  for (k in 1:max_iter) {
    term <- term * x / k
    s_new <- s + term
    if (abs(s_new - s) < tol) {
      return(list(aproksimasi = s_new, iterasi = k, suku = k + 1))
    }
    s <- s_new
  }
  list(aproksimasi = s, iterasi = max_iter, suku = max_iter + 1)
}
cat("\n=== LATIHAN 4: exp_maclaurin_tol(0.5) ===\n")
print(exp_maclaurin_tol(0.5, tol = 1e-8))

# Latihan 5: grafik jumlah suku vs galat absolut (skala log y, base R)
suku_vec <- 1:11
approx_e05 <- sapply(suku_vec, function(m) exp_terms(0.5, m))
err_e05 <- abs(exp(0.5) - approx_e05)

plot(suku_vec, err_e05, type = "b", log = "y",
     main = "Jumlah Suku vs Galat Absolut (e^0.5)",
     xlab = "Jumlah Suku", ylab = "Galat Absolut (log10)")