#==========================
#       Import Data
#==========================
library(readxl)
library(writexl)
library(dplyr)
library(lubridate)
library(ggplot2)
library(psych)
library(tseries)
library(forecast)
library(FinTS)
library(EnvStats)
library(goftest)
library(rugarch)
library(extRemes)
library(POT)
library(moments)
library(evir)
library(ismev)
library(lmtest)
library(fitdistrplus)
library(Kendall)
library(trend)
library(evir)
library(MASS)
library(gridExtra)

dataP <- read_excel("D:/1. Tugas Akhir/Data/DataP.xlsx")
dataZ <- read_excel("D:/1. Tugas Akhir/Data/DataZ.xlsx")

# Mengubah Payment Date menjadi format Date
dataZ$`Payment Date` <- as.Date(dataZ$`Payment Date`)
dataP$`Payment Date` <- as.Date(dataP$`Payment Date`)

# Mengubah nama variabel
colnames(dataZ) <- c("Date", "Claim")
colnames(dataP) <- c("Date", "Claim")

#=============================
#  PEMERIKSAAN AWAL DATA
#=============================
# Struktur data
str(dataZ)
str(dataP)

# Ringkasan data
summary(dataZ)
summary(dataP)

# Observasi awal dan akhir
head(dataZ)
head(dataP)

tail(dataZ)
tail(dataP)

# Missing value
colSums(is.na(dataZ))
colSums(is.na(dataP))

# Rentang periode observasi
range(dataZ$Date)
range(dataP$Date)

#==============================
#   AGREGASI KLAIM MINGGUAN
#==============================
# Minggu didefinisikan Minggu-Sabtu (week_start = 7)

weeklyZ <- dataZ %>%
  mutate(
    Week = floor_date(
      Date,
      unit = "week",
      week_start = 7
    )
  ) %>%
  group_by(Week) %>%
  summarise(
    TotalClaim = sum(Claim, na.rm = TRUE),
    .groups = "drop"
  )

weeklyP <- dataP %>%
  mutate(
    Week = floor_date(
      Date,
      unit = "week",
      week_start = 7
    )
  ) %>%
  group_by(Week) %>%
  summarise(
    TotalClaim = sum(Claim, na.rm = TRUE),
    .groups = "drop"
  )

#==========================================================
#      MEMBUAT DERET MINGGU LENGKAP
#==========================================================
# Kalender dibuat TERPISAH untuk masing-masing perusahaan
# agar tidak membuat observasi nol di luar periode pengamatan.

all_weeks_Z <- data.frame(
  Week = seq(
    from = min(weeklyZ$Week),
    to   = max(weeklyZ$Week),
    by   = "week"
  )
)

all_weeks_P <- data.frame(
  Week = seq(
    from = min(weeklyP$Week),
    to   = max(weeklyP$Week),
    by   = "week"
  )
)

#==========================================================
#       MELENGKAPI MINGGU TANPA KLAIM
#==========================================================

weeklyZ <- all_weeks_Z %>%
  left_join(weeklyZ, by = "Week") %>%
  mutate(
    TotalClaim = ifelse(is.na(TotalClaim), 0, TotalClaim)
  )

weeklyP <- all_weeks_P %>%
  left_join(weeklyP, by = "Week") %>%
  mutate(
    TotalClaim = ifelse(is.na(TotalClaim), 0, TotalClaim)
  )

#================================
#   MENGHAPUS MINGGU PARSIAL
#===============================

# Data Z berakhir 13 Juni 2026.
# Minggu 7-13 Juni lengkap, sehingga tidak perlu dihapus.

# Data P berakhir 22 Juni 2026.
# Minggu 21-27 Juni hanya teramati sampai 22 Juni,
# sehingga merupakan minggu parsial dan dikeluarkan.

weeklyP <- weeklyP %>%
  filter(Week < as.Date("2026-06-21"))

#================================
#  PEMERIKSAAN HASIL AGREGASI
#================================

# Rentang waktu
range(weeklyZ$Week)
range(weeklyP$Week)

# Observasi terakhir
tail(weeklyZ)
tail(weeklyP)

# Jumlah observasi
nrow(weeklyZ)
nrow(weeklyP)

# Cek missing value
sum(is.na(weeklyZ))
sum(is.na(weeklyP))

# Cek minggu dengan total klaim nol
sum(weeklyZ$TotalClaim == 0)
sum(weeklyP$TotalClaim == 0)

# Tampilkan minggu dengan klaim nol, jika ada
weeklyZ %>%
  filter(TotalClaim == 0)

weeklyP %>%
  filter(TotalClaim == 0)

#==========================
#           EDA
#==========================
str(weeklyZ)
str(weeklyP)

summary(weeklyZ)
summary(weeklyP)

describe(weeklyZ$TotalClaim)
describe(weeklyP$TotalClaim)

kurtosis(weeklyP$TotalClaim)
kurtosis(weeklyZ$TotalClaim)

# Varians kedua perusahaan
var(weeklyZ$TotalClaim)
var(weeklyP$TotalClaim)

#==========================
#      Visualisasi
#==========================
# Histogram
ggplot(weeklyZ, aes(x = TotalClaim)) +
  geom_histogram(bins = 30, fill = "#1F77B4", color = "black") +
  labs(title = "Histogram Weekly Aggregate Claim PT Asuransi XYZ",
       x = "Total Claim (Rp)",
       y = "Frekuensi") +
  theme_minimal()

ggplot(weeklyP, aes(x = TotalClaim)) +
  geom_histogram(bins = 30, fill = "#D62728", color = "black") +
  labs(title = "Histogram Weekly Aggregate Claim PT Asuransi ABC",
       x = "Total Claim (Rp)",
       y = "Frekuensi") +
  theme_minimal()

# Boxplot
ggplot(weeklyZ, aes(y = TotalClaim)) +
  geom_boxplot(fill = "#1F77B4") +
  labs(title = "Boxplot Weekly Aggregate Claim PT Asuransi XYZ",
       x = NULL,                    
       y = "Total Claim (Rp)") +
  theme_minimal()

ggplot(weeklyP, aes(y = TotalClaim)) +
  geom_boxplot(fill = "#D62728") +
  labs(title = "Boxplot Weekly Aggregate Claim PT Asuransi ABC",
       x = NULL,                    
       y = "Total Claim (Rp)") +
  theme_minimal()

# Time Series Plot 
ggplot(weeklyZ, aes(x = Week, y = TotalClaim)) +
  geom_line(color = "#1F77B4", linewidth = 0.8) +
  labs(title = "Time Series Weekly Aggregate Claim PT Asuransi XYZ",
       x = "Week",
       y = "Total Claim (Rp)") +
  theme_minimal()

# Time series P
ggplot(weeklyP, aes(x = Week, y = TotalClaim)) +
  geom_line(color = "#D62728", linewidth = 0.8) +
  labs(title = "Time Series Weekly Aggregate Claim PT Asuransi ABC",
       x = "Week",
       y = "Total Claim (Rp)") +
  theme_minimal()

#==========================
#      ARMA-GARCH
#==========================
# Stasioneritas tehadap Varians 
# Membuat variabel semester
weeklyZ$Semester <- paste0(
  year(weeklyZ$Week), "-S",
  ifelse(month(weeklyZ$Week) <= 6, 1, 2)
)

weeklyP$Semester <- paste0(
  year(weeklyP$Week), "-S",
  ifelse(month(weeklyP$Week) <= 6, 1, 2)
)

# Boxplot semesteran PT Asuransi XYZ
ggplot(weeklyZ, aes(x = factor(Semester), y = TotalClaim)) +
  geom_boxplot(fill = "#1F77B4") +
  labs(title = "Boxplot Weekly Aggregate Claim PT Asuransi XYZ per Semester",
       x = "Semester",
       y = "Total Claim (Rp)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Boxplot semesteran PT Asuransi ABC
ggplot(weeklyP, aes(x = factor(Semester), y = TotalClaim)) +
  geom_boxplot(fill = "#D62728") +
  labs(title = "Boxplot Weekly Aggregate Claim PT Asuransi ABC per Semester",
       x = "Semester",
       y = "Total Claim (Rp)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Lambda 
lambda_Z <- BoxCox.lambda(weeklyZ$TotalClaim + 1)
lambda_P <- BoxCox.lambda(weeklyP$TotalClaim)
lambda_Z
lambda_P

# Transformasi log
weeklyZ$BCClaim <- BoxCox(weeklyZ$TotalClaim + 1,lambda_Z)
weeklyP$BCClaim <- BoxCox(weeklyP$TotalClaim, lambda_P)

# Lambda setelah transformasi
lambda_Z_after <- BoxCox.lambda(weeklyZ$BCClaim + 1)
lambda_P_after <- BoxCox.lambda(weeklyP$BCClaim)

lambda_Z_after
lambda_P_after

# Perusahaan XYZ FIX 
par(mfrow = c(1,2))
plot(weeklyZ$TotalClaim,
     type="l",
     main="PT Asuransi XYZ Sebelum Transformasi",
     xlab = "Minggu",
     ylab = "Total Klaim",
)
plot(log1p(weeklyZ$BCClaim),
     type="l",
     main="PT ASuransi XYZ Setelah Transformasi",
     xlab = "Minggu",
     ylab = "Shifted Box-Cox",
)

# Perusahaan ABC FIX
par(mfrow = c(1,2))
plot(weeklyP$TotalClaim,
     type="l",
     main="PT Asuransi ABC Sebelum Transformasi",
     xlab = "Minggu",
     ylab = "Total Klaim",
)
plot(weeklyP$BCClaim,
  type = "l",
  main = "PT Asuransi ABC Setelah Transformasi",
  xlab = "Minggu",
  ylab = "Box-Cox Total Klaim"
)
# Kesimpulan : Hasil Transformasi berhasil menstabilkan varians dari data tersebut
 
# Membuat variabel semester
weeklyZ$Semester <- paste0(
  year(weeklyZ$Week), "-S",
  ifelse(month(weeklyZ$Week) <= 6, 1, 2)
)

weeklyP$Semester <- paste0(
  year(weeklyP$Week), "-S",
  ifelse(month(weeklyP$Week) <= 6, 1, 2)
)

# Boxplot semesteran PT Asuransi XYZ setelah transformasi
ggplot(weeklyZ, aes(x = factor(Semester), y = BCClaim)) +
  geom_boxplot(fill = "#1F77B4") +
  labs(title = "Boxplot Weekly Aggregate Claim PT Asuransi XYZ Setelah Transformasi",
       x = "Semester",
       y = "Box-Cox Total Claim") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Boxplot semesteran PT Asuransi ABC setelah transformasi
ggplot(weeklyP, aes(x = factor(Semester), y = BCClaim)) +
  geom_boxplot(fill = "#D62728") +
  labs(title = "Boxplot Weekly Aggregate Claim PT Asuransi ABC Setelah Transformasi",
       x = "Semester",
       y = "Box-Cox Total Claim") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

# Stasioneritas terhadap Mean 
par(mfrow = c(1,2), mar = c(4, 4, 4, 1))
acf(weeklyZ$BCClaim,lag.max = 30, main = "ACF PT Asuransi XYZ Sebelum Differencing")
pacf(weeklyZ$BCClaim,lag.max = 30, main = "PACF PT Asuransi XYZ Sebelum Differencing")

par(mfrow = c(1,2), mar = c(4, 4, 4, 1))
acf(weeklyP$BCClaim, lag.max = 30, main = "ACF PT Asuransi ABC Sebelum Differencing")
pacf(weeklyP$BCClaim,lag.max = 30, main = "PACF PT Asuransi ABC Sebelum Differencing")

# Uji ADF Awal 
adf.test(weeklyP$BCClaim) # belum stasioner
adf.test(weeklyZ$BCClaim) # belum stasioner

# Step differencing
seriesZ <- diff(weeklyZ$BCClaim, differences = 1)
seriesP <- diff(weeklyP$BCClaim, differences = 1) # sesuai bab 2

adf.test(seriesZ)
# Data PT Asuransi XYZ sudah stasioner terhadap mean 
adf.test(seriesP)
# Data PT Asuransi ABC sudah stasioner terhadap mean 

#==================================================
#          IDENTIFIKASI MODEL ARMA
#==================================================

# Plot ACF PACF SETELAH Differencing
par(mfrow = c(1,2))
acf(seriesZ,  lag.max = 30, main = "ACF PT Asuransi XYZ Setelah Differencing")
pacf(seriesZ, lag.max = 30, main = "PACF PT Asuransi XYZ  Setelah Differencing")

hasil_acf <- acf(seriesZ, lag.max = 30, plot = FALSE)
batas_acf <- qnorm(0.975) / sqrt(length(seriesZ))
lag_acf <- which(
  abs(as.vector(hasil_acf$acf)[-1]) > batas_acf
)
lag_acf

par(mfrow = c(1,2))
acf(seriesP,  lag.max = 30, main = "ACF PT Asuransi ABC Setelah Differencing")
pacf(seriesP, lag.max = 30, main = "PACF PT Asuransi ABC Setelah Differencing")

hasil_acf <- acf(seriesP, lag.max = 30, plot = FALSE)
batas_acf <- qnorm(0.975) / sqrt(length(seriesP))
lag_acf <- which(
  abs(as.vector(hasil_acf$acf)[-1]) > batas_acf
)
lag_acf

# Simulasi Model 
# Perusahaan XYZ
z_ma1    <- Arima(seriesZ, order = c(0,0,1))
z_ar1    <- Arima(seriesZ, order = c(1,0,0))
z_ar2    <- Arima(seriesZ, order = c(2,0,0))
z_arma11 <- Arima(seriesZ, order = c(1,0,1))

# Perusahaan ABC 
p_ar1   <- Arima(seriesP, order = c(1,0,0))
p_ma1   <- Arima(seriesP, order = c(0,0,1))
p_ma2   <- Arima(seriesP, order = c(0,0,2))
p_arma11<- Arima(seriesP, order = c(1,0,1))

# Identifikasi Signifikansi orde 
# Perusahaan XYZ
# Signifikansi parameter
coeftest(z_ar1)
coeftest(z_ar2)
coeftest(z_ma1)
coeftest(z_arma11)
# Kesimpulan : lanjut semua 

# Perusahaan ABC
# Signifikansi parameter
coeftest(p_ar1)
coeftest(p_ma1)
coeftest(p_ma2)
coeftest(p_arma11) 
# Kesimpulan : yg lanjut ar1, ma1 dan ma2

# Uji White Noise Kandidat Model
# PT Asuransi XYZ
lags <- c(1, 12, 24, 36, 48)
hasilLB <- data.frame(
  Lag = lags,
  z_ar1 = sapply(lags, function(k) Box.test(residuals(z_ar1), lag=k, type="Ljung-Box")$p.value),
  z_ar2 = sapply(lags, function(k) Box.test(residuals(z_ar2), lag=k, type="Ljung-Box")$p.value),
  z_arma11 = sapply(lags, function(k) Box.test(residuals(z_arma11), lag=k, type="Ljung-Box")$p.value),
  z_ma1 = sapply(lags, function(k) Box.test(residuals(z_ma1), lag=k, type="Ljung-Box")$p.value)
)
hasilLB
# Kesimpulan : Belum ada model ARIMA yg layak untuk lanjut ke pemilihan model ARIMA terbaik

# PT Asuransi ABC 
lags <- c(1, 12, 24, 36, 48)
hasilLB <- data.frame(
  Lag = lags,
  p_ma2 = sapply(lags, function(k) Box.test(residuals(p_ma2), lag=k, type="Ljung-Box")$p.value),
  p_ma1 = sapply(lags, function(k) Box.test(residuals(p_ma1), lag=k, type="Ljung-Box")$p.value),
  p_ar1 = sapply(lags, function(k) Box.test(residuals(p_ar1), lag=k, type="Ljung-Box")$p.value)
)
hasilLB
# Kesimpulan : Model p_ma2 dan p_ma1 yg layak untuk lanjut pemilihan model terbaik

#==================================================
#       IDENTIFIKASI MODEL ARIMA SUBSET XYZ
#==================================================
# Ekspor seriesZ
save(seriesZ, file = "D:/1. Tugas Akhir/Data/seriesZ.RData")

# Buka File baru untuk pemodelan ARIMA SUBSET
model_lolos
# Kesimpulan : Terdapat 21 Model yang lolos dengan batasan jumlah lag 3 
# => diambil 5 terbaik based on AIC

# Urutkan berdasarkan AIC terkecil
model_lolos_urut <- model_lolos[
  order(model_lolos$AIC),
]

# Ambil 5 model terbaik
top5_ARIMA <- head(model_lolos_urut, 5)
top5_ARIMA

# Signifikansi Parameter
baca_lag <- function(x) {
  if (is.na(x) || x == "-") return(integer(0))
  as.integer(strsplit(as.character(x), ",")[[1]])
}

for (i in seq_len(nrow(top5_ARIMA))) {
  ar <- baca_lag(top5_ARIMA$AR[i])
  ma <- baca_lag(top5_ARIMA$MA[i])
  
  p <- if (length(ar)) max(ar) else 0
  q <- if (length(ma)) max(ma) else 0
  
  fixed <- c(rep(0, p + q), NA_real_)
  fixed[ar]     <- NA
  fixed[p + ma] <- NA
  
  fit <- Arima(seriesZ, order = c(p, 0, q), include.mean = TRUE,
               fixed = fixed, method = "ML")
  
  print(sprintf("=== MODEL %d | AR: %s | MA: %s | AIC: %.2f ===",
                i, top5_ARIMA$AR[i], top5_ARIMA$MA[i], AIC(fit)))
  print(coeftest(fit))
}

# 1. Menentukan lag pengujian Ljung-Box
lag_uji <- c(1, 12, 24, 36, 48)

# 2. Menyiapkan penyimpanan hasil
hasil_LjungBox <- data.frame(
  Lag = lag_uji
)

# 3. Melakukan fitting dan uji Ljung-Box untuk setiap model
baca_lag <- function(x) {
  if (is.na(x) || x == "-") return(integer(0))
  as.integer(strsplit(as.character(x), ",")[[1]])
}

for (i in seq_len(nrow(top5_ARIMA))) {
  
  ar <- baca_lag(top5_ARIMA$AR[i])
  ma <- baca_lag(top5_ARIMA$MA[i])
  
  p <- if (length(ar)) max(ar) else 0
  q <- if (length(ma)) max(ma) else 0
  
  fixed <- c(rep(0, p + q), NA_real_)
  fixed[ar] <- NA
  fixed[p + ma] <- NA
  
  fit <- Arima(
    seriesZ,
    order = c(p, 0, q),
    include.mean = TRUE,
    fixed = fixed,
    method = "ML"
  )
  
  # 4. Menghitung p-value Ljung-Box
  jumlah_parameter <- length(ar) + length(ma)
  
  p_value <- sapply(lag_uji, function(lag) {
    
    if (lag <= jumlah_parameter) {
      return(NA_real_)
    }
    
    Box.test(
      residuals(fit),
      lag = lag,
      type = "Ljung-Box",
      fitdf = jumlah_parameter
    )$p.value
  })
  
  # 5. Menyimpan hasil setiap model
  nama_model <- paste0("Model ", i)
  
  hasil_LjungBox[[nama_model]] <- p_value
}

# 6. Menampilkan tabel hasil
print(hasil_LjungBox)

# Pemilihan Model Terbaik
hasil_AICABC <- data.frame(
  Model = c("MA1", "MA2"),
  AIC   = c(AIC(p_ma1), AIC(p_ma2))
)
hasil_AICABC[order(hasil_AICABC$AIC), ]

hasil_AICXYZ <- top5_ARIMA[, c("AR", "MA", "AIC")]
hasil_AICXYZ <- hasil_AICXYZ[order(hasil_AICXYZ$AIC), ]
hasil_AICXYZ

# Model ARIMA terpilih
# model_XYZ = ARIMA ([8,15],1,[1,14,16]
# modelABC = p_ma2

#==================================================
# MENGAMBIL MODEL ARIMA DENGAN AIC TERKECIL
#==================================================
y <- seriesZ
# 1. Mengambil model dengan AIC terkecil
idx_min <- which.min(hasil_AICXYZ$AIC)
ARIMA_XYZ <- model_lolos[idx_min, ]
ARIMA_XYZ

ARIMA_ABC <- p_ma2
ARIMA_ABC

class(ARIMA_XYZ)
str(ARIMA_XYZ)

# 2. Membangun ulang model ARIMA terpilih
# Ambil lag AR dan MA dari baris terpilih
lag_ar <- sort(unique(as.numeric(strsplit(ARIMA_XYZ$AR, ",")[[1]])))
lag_ma <- sort(unique(as.numeric(strsplit(ARIMA_XYZ$MA, ",")[[1]])))

# Order maksimum
p <- max(lag_ar)
q <- max(lag_ma)

# fixed: panjang p + q + 1 (AR, MA, mean)
fixed <- rep(0, p + q + 1)

# Bebaskan AR & MA terpilih + mean
fixed[lag_ar]     <- NA
fixed[p + lag_ma] <- NA
fixed[p + q + 1]  <- NA

stopifnot(length(fixed) == p + q + 1)

# Fit ulang
fit_ARIMA_XYZ <- forecast::Arima(
  y,
  order = c(p, 0, q),
  include.mean = TRUE,
  fixed = fixed,
  method = "ML"
)
summary(fit_ARIMA_XYZ)
summary(p_ma2)

#==================================================
#          MENGAMBIL RESIDUAL ARIMA
#==================================================
residZ <- as.numeric(residuals(fit_ARIMA_XYZ))
residP <- as.numeric(residuals(p_ma2))

# Histogram Residual ARIMA
ggplot(data.frame(Residual = residZ), aes(x = Residual)) +
  geom_histogram(bins = 30, fill = "#1F77B4", color = "black") +
  labs(title = "Histogram Residual PT Asuransi XYZ",
       x = "Residual",
       y = "Frekuensi") +
  theme_minimal()

ggplot(data.frame(Residual = residP), aes(x = Residual)) +
  geom_histogram(bins = 30, fill = "#D62728", color = "black") +
  labs(title = "Histogram Residual PT Asuransi ABC",
       x = "Residual",
       y = "Frekuensi") +
  theme_minimal()

#==================================================
#          Uji Kesesuaian Distribusi
#==================================================
par(mfrow = c(1, 2))
# Cullen-Frey PT Asuransi XYZ
descdist(residZ, discrete = FALSE, boot = 1000)
# Cullen-Frey PT Asuransi ABC
descdist(residP, discrete = FALSE, boot = 1000)

# Mengestimasi parameter dengan MLE
set.seed(21)
# Fit Normal
fitZ_norm <- fitdist(residZ, "norm")
fitP_norm <- fitdist(residP, "norm")

# Fit Student-t
# Fungsi PDF Student-t
dstd_t <- function(x, mean, sd, df){
  dt((x - mean) / sd, df = df) / sd
}
# Fungsi CDF Student-t
pstd_t <- function(q, mean, sd, df){
  pt((q - mean) / sd, df = df)
}

fitZ_t <- fitdist(residZ, "std_t",
                  start = list(mean = mean(residZ),
                               sd = sd(residZ),
                               df = 5),
                  lower = c(-Inf, 0.001, 2.01))

fitP_t <- fitdist(residP, "std_t",
                  start = list(mean = mean(residP),
                               sd = sd(residP),
                               df = 5),
                  lower = c(-Inf, 0.001, 2.01))


# Anderson-Darling Student-t untuk PT Asuransi XYZ
ad_Z_t <- ad.test(residZ,null = pstd_t,mean = fitZ_t$estimate["mean"],
                  sd = fitZ_t$estimate["sd"],
                  df = fitZ_t$estimate["df"],
                  estimated = TRUE)

# Anderson-Darling Student-t PT Asuransi ABC
ad_P_t <- ad.test(residP,null = pstd_t,mean = fitP_t$estimate["mean"],
                  sd = fitP_t$estimate["sd"],
                  df = fitP_t$estimate["df"],
                  estimated = TRUE)
ad_Z_t
ad_P_t

# AIC untuk PT XYZ
AIC(fitZ_norm)
AIC(fitZ_t)
# AIC untuk PT ABC
AIC(fitP_norm)
AIC(fitP_t)
# GOF Normal PT Asuransi XYZ
gofTest(residZ,distribution = "norm", test = "ad")
# GOF Normal PT Asuransi ABC
gofTest(residP, distribution = "norm",test = "ad")
# Kesimpulan : distribusi Student-t dipilih sbg distribusi inovasi

#==================================================
#          IDENTIFIKASI MODEL GARCH
#==================================================
# Perusahaan XYZ
for (i in seq_len(nrow(top5_ARIMA))) {
  ar <- baca_lag(top5_ARIMA$AR[i])           
  ma <- baca_lag(top5_ARIMA$MA[i])           
  p  <- if (length(ar)) max(ar) else 0        
  q  <- if (length(ma)) max(ma) else 0        
  fixed <- c(rep(0, p + q), NA_real_)         
  fixed[ar]     <- NA                         
  fixed[p + ma] <- NA                        
  fit <- Arima(seriesZ, order = c(p, 0, q),   
               include.mean = TRUE, fixed = fixed, method = "ML")
  print(sprintf("=== MODEL %d | AR: %s | MA: %s ",
                i, top5_ARIMA$AR[i], top5_ARIMA$MA[i]))
  
  print(ArchTest(residuals(fit), lags = 12))
  print(ArchTest(residuals(fit), lags = 24))
  print(ArchTest(residuals(fit), lags = 52))
}

# Perusahaan ABC
ArchTest(residuals(p_ma2), lags = 12)
ArchTest(residuals(p_ma2), lags = 24)
ArchTest(residuals(p_ma2), lags = 52) # Ada efek ARCH

# Melihat Plot ACF & PACF Squared Residual sebelum GARCH
# Perusahaan XYZ 
par(mfrow = c(1,2))
acf((residuals(fit_ARIMA_XYZ))^2,main = "ACF Residual Kuadrat PT Asuransi XYZ")
pacf((residuals(fit_ARIMA_XYZ))^2,main = "PACF Residual Kuadrat PT Asuransi XYZ")

# Perusahaan ABC
par(mfrow = c(1,2))
acf((residuals(p_ma2))^2,main = "ACF Residual Kuadrat PT Asuransi ABC")
pacf((residuals(p_ma2))^2,main = "PACF Residual Kuadrat PT Asuransi  ABC")

# ============================================================
#                     FIT MODEL GARCH
# ============================================================
y <- as.numeric(seriesZ)
orde_GARCH <- list(c(1,1), c(1,2), c(2,1), c(2,2))
dist_model <- "std"

fit_garch_list <- list()

for (i in seq_len(nrow(top5_ARIMA))) {
  ar <- baca_lag(top5_ARIMA$AR[i])
  ma <- baca_lag(top5_ARIMA$MA[i])
  p  <- if (length(ar)) max(ar) else 0
  q  <- if (length(ma)) max(ma) else 0
  
  fixed <- list()
  if (p > 0) for (k in seq_len(p))
    if (!(k %in% ar)) fixed[[paste0("ar", k)]] <- 0
  if (q > 0) for (k in seq_len(q))
    if (!(k %in% ma)) fixed[[paste0("ma", k)]] <- 0
  
  label_arma <- sprintf("AR[%s]_MA[%s]",
                        if (length(ar)) paste(ar, collapse = ",") else "-",
                        if (length(ma)) paste(ma, collapse = ",") else "-")
  
  for (j in seq_along(orde_GARCH)) {
    orde <- orde_GARCH[[j]]
    
    spec <- ugarchspec(
      variance.model     = list(model = "sGARCH", garchOrder = orde),
      mean.model         = list(armaOrder = c(p, q), include.mean = FALSE),
      distribution.model = dist_model,
      fixed.pars         = if (length(fixed)) fixed else NULL
    )
    
    fit <- tryCatch(ugarchfit(spec, data = y, solver = "hybrid"),
                    error = function(e) NULL)
    
    label <- sprintf("%s_GARCH(%d,%d)", label_arma, orde[1], orde[2])
    fit_garch_list[[label]] <- fit     # ← simpan fit langsung
  }
}


# Company P
# GARCH (1,0)
specP10 <- ugarchspec(
  variance.model = list(model = "sGARCH",
                        garchOrder = c(1,0)),
  mean.model = list(armaOrder = c(0,2),
                    include.mean = FALSE),
  distribution.model = "std")

fitP10 <- ugarchfit(spec = specP10,
                    data = seriesP)

# GARCH(1,1)
specP11 <- ugarchspec(
  variance.model = list(model = "sGARCH",
                        garchOrder = c(1,1)),
  mean.model = list(armaOrder = c(0,2),
                    include.mean = FALSE),
  distribution.model = "std")

fitP11 <- ugarchfit(spec = specP11,
                    data = seriesP)

# GARCH(1,2)
specP12 <- ugarchspec(
  variance.model = list(model = "sGARCH",
                        garchOrder = c(1,2)),
  mean.model = list(armaOrder = c(0,2),
                    include.mean = FALSE),
  distribution.model = "std")

fitP12 <- ugarchfit(spec = specP12,
                    data = seriesP)

# GARCH(2,1)
specP21 <- ugarchspec(
  variance.model = list(model = "sGARCH",
                        garchOrder = c(2,1)),
  mean.model = list(armaOrder = c(0,2),
                    include.mean = FALSE),
  distribution.model = "std")

fitP21 <- ugarchfit(spec = specP21,
                    data = seriesP)

# GARCH(2,2)
specP22 <- ugarchspec(
  variance.model = list(model = "sGARCH",
                        garchOrder = c(2,2)),
  mean.model = list(armaOrder = c(0,2),
                    include.mean = FALSE),
  distribution.model = "std")

fitP22 <- ugarchfit(spec = specP22,
                    data = seriesP)

# Identifikasi parameter 
status_signif <- data.frame()

for (label in names(fit_garch_list)) {
  fit <- fit_garch_list[[label]]
  
  if (is.null(fit)) {
    print(sprintf("=== %s | GAGAL ===", label)); next
  }
  
  # Parse lag AR/MA dan orde GARCH dari label
  lag_ar <- baca_lag(sub(".*AR\\[(.*?)\\].*", "\\1", label))
  lag_ma <- baca_lag(sub(".*MA\\[(.*?)\\].*", "\\1", label))
  orde   <- as.integer(strsplit(sub(".*GARCH\\((\\d+),(\\d+)\\).*", "\\1\\2", label), "")[[1]])
  
  mat  <- fit@fit$matcoef
  pval <- mat[, 4]; names(pval) <- rownames(mat)
  
  nama_wajib <- c(
    paste0("ar", lag_ar),
    paste0("ma", lag_ma),
    "omega",
    paste0("alpha", seq_len(orde[1])),
    paste0("beta",  seq_len(orde[2]))
  )
  
  pval_wajib <- pval[nama_wajib]
  lolos <- length(pval_wajib) == length(nama_wajib) &&
    all(is.finite(pval_wajib)) &&
    all(pval_wajib < 0.05)
  
  print(sprintf("=== %s | AIC: %.4f | %s ===",
                label, infocriteria(fit)[1],
                if (lolos) "SIGNIFIKAN" else "TIDAK"))
  print(round(mat, 4))
  
  status_signif <- rbind(status_signif, data.frame(
    Model = label, AIC = infocriteria(fit)[1], Lolos = lolos,
    stringsAsFactors = FALSE
  ))
}

model_lolos_signif <- subset(status_signif, Lolos == TRUE)
model_lolos_signif <- model_lolos_signif[order(model_lolos_signif$AIC), ]
rownames(model_lolos_signif) <- NULL
print(model_lolos_signif)

round(fitP10@fit$matcoef, 4) # parameter Signifikan
round(fitP11@fit$matcoef, 4) 
round(fitP12@fit$matcoef, 4)
round(fitP21@fit$matcoef, 4)
round(fitP22@fit$matcoef, 4)

#AIC 
# XYZ
model_lolos_signif[, c("Model", "AIC")]
print(model_lolos_signif[1, c("Model", "AIC")])

# ABC
aic_P <- sapply(list(
  "ARCH(1)"     = fitP10,
  "GARCH(1,1)" = fitP11,
  "GARCH(1,2)" = fitP12,
  "GARCH(2,1)" = fitP21,
  "GARCH(2,2)" = fitP22
), function(x) infocriteria(x)["Akaike", 1])
aic_P
print(aic_P[which.min(aic_P)])

#==================================================
#       DEFINISI MODEL GARCH TERPILIH
#==================================================
# model_XYZ = AR[8,14,15]_MA[1,5,14]_GARCH(1,1)
# model_ABC = ARIMA (0,1,2) GARCH(1,0)

# PT Asuransi XYZ
model_XYZ <- as.character(model_lolos_signif$Model[1])
fitXYZ <- fit_garch_list[[model_XYZ]]

# PT Asuransi ABC
fitABC <- fitP10

#==================================================
#            Plot ACF dan PACF kuadrat 
#==================================================
stdresidZ <- as.numeric(residuals(fitXYZ, standardize = TRUE))
acf(stdresidZ^2, lag.max = 30, main = "ACF Standardized Residual Kuadrat PT Asuransi XYZ")
pacf(stdresidZ^2, lag.max = 30, main = "PACF Standardized Residual Kuadrat PT Asuransi XYZ")

stdresidP <- as.numeric(residuals(fitABC, standardize = TRUE))
acf(stdresidP^2, lag.max = 30, main = "ACF Standardized Residual PT Asuransi ABC")
pacf(stdresidP^2, lag.max = 30, main = "PACF Standardized Residual PT Asuransi ABC")

# Test ARCH-LM (after)
options(digits = 12)
ArchTest(residuals(fitXYZ, standardize = TRUE), lags = 12)
ArchTest(residuals(fitXYZ, standardize = TRUE), lags = 24)
ArchTest(residuals(fitXYZ, standardize = TRUE), lags = 52)

ArchTest(residuals(fitABC, standardize = TRUE), lags = 12)
ArchTest(residuals(fitABC, standardize = TRUE), lags = 24)
ArchTest(residuals(fitABC, standardize = TRUE), lags = 52)

# Ljung-Box Test standardized residual PT Asuransi XYZ
lags <- c(1, 12, 24, 36, 48)

hasilLB <- data.frame(
  Lag = lags,
  P_Value = sapply(lags, function(k) {
    Box.test(residuals(fitXYZ, standardize = TRUE), lag = k, type = "Ljung-Box")$p.value
  })
)
hasilLB

# Ljung-Box Test standardized residual PT Asuransi ABC
lags <- c(1, 12, 24, 36, 48)

hasilLB <- data.frame(
  Lag = lags,
  P_Value = sapply(lags, function(k) {
    Box.test(residuals(fitABC, standardize = TRUE), lag = k, type = "Ljung-Box")$p.value
  })
)
hasilLB

#==================================================
#             Extreme Value Theory
#==================================================
par(mfrow = c(1,2))
# Histogram
ggplot(data.frame(Residual = stdresidZ), aes(x = Residual)) +
  geom_histogram(bins = 30, fill = "#1F77B4", color = "black") +
  labs(title = "Histogram Standardized Residual PT Asuransi XYZ",
       x = "Standardized Residual",
       y = "Frekuensi") +
  theme_minimal()

ggplot(data.frame(Residual = stdresidP), aes(x = Residual)) +
  geom_histogram(bins = 30, fill = "#D62728", color = "black") +
  labs(title = "Histogram Standardized Residual PT Asuransi ABC",
       x = "Standardized Residual",
       y = "Frekuensi") +
  theme_minimal()

# Statistik deskriptif
descdist(stdresidZ, discrete = FALSE, boot = 1000)
descdist(stdresidP, discrete = FALSE, boot = 1000)

# Kurtosis
kurtosis(stdresidZ)
kurtosis(stdresidP)

# Skewness
skewness(stdresidZ)
skewness(stdresidP)

#========================
#  MANN-KENDALL TEST
#========================
# PT Asuransi XYZ
MannKendall(stdresidZ)
MannKendall(stdresidP)

#========================================
#    MEAN RESIDUAL LIFE PLOT (MRLP)
#========================================
par(mfrow = c(1, 1))
par(mar = c(5, 5, 4, 2) + 0.1)

persentil <- c(
  0.75, 0.775, 0.80, 0.825, 0.85,
  0.875, 0.90, 0.925, 0.95, 0.975, 0.99
)

#========================================
# PT ASURANSI XYZ
#========================================
# MRLP keseluruhan
par(ann = FALSE)
mrl.plot(stdresidZ)
title(main = "MRL Plot Standardized Residual — PT Asuransi XYZ",
      xlab = "Threshold",
      ylab = "Mean Excess")

thresh_z <- quantile(stdresidZ, probs = persentil)
abline(v = thresh_z, col = "red", lty = 2)

# Rentang kandidat threshold sekitar 0,5–1,5
hasil_threshold_Z <- data.frame(
  Persentil = persentil * 100,
  Threshold = as.numeric(thresh_z)
)

hasil_threshold_Z[
  hasil_threshold_Z$Threshold >= 0.5 &
    hasil_threshold_Z$Threshold <= 1.5,
]

# MRLP zoom-in XYZ
par(ann = FALSE)
mrl.plot(stdresidZ, umin = 0, umax = 2)
abline(
  v = thresh_z[thresh_z >= 0.5 & thresh_z <= 1.5],
  col = "red",
  lty = 2
)

#========================================
# PT ASURANSI ABC
#========================================
# MRLP keseluruhan
par(ann = FALSE)
mrl.plot(stdresidP)
title(main = "MRL Plot Standardized Residual — PT Asuransi ABC",
      xlab = "Threshold",
      ylab = "Mean Excess")

thresh_p <- quantile(stdresidP, probs = persentil)
abline(v = thresh_p, col = "red", lty = 2)

# Rentang kandidat threshold sekitar 0,7–1,5
hasil_threshold_P <- data.frame(
  Persentil = persentil * 100,
  Threshold = as.numeric(thresh_p)
)

hasil_threshold_P[
  hasil_threshold_P$Threshold >= 0.7 &
    hasil_threshold_P$Threshold <= 1.5,
]

# MRLP zoom-in ABC
par(ann = FALSE)
mrl.plot(stdresidP, umin = 0, umax = 2)
abline(
  v = thresh_p[thresh_p >= 0.7 & thresh_p <= 1.5],
  col = "red",
  lty = 2
)

# ============================================================
# PEMILIHAN KANDIDAT THRESHOLD BERDASARKAN PERSENTIL
# ============================================================
persentil <- c(
  0.75, 0.775, 0.80, 0.825, 0.85,
  0.875, 0.90, 0.925, 0.95, 0.975, 0.99
)

# PT Asuransi XYZ
threshold_Z <- data.frame(
  Persentil = persentil * 100,
  Threshold = as.numeric(
    quantile(stdresidZ, probs = persentil, na.rm = TRUE)
  )
)

threshold_Z$Jumlah_Ekstrem <- sapply(
  threshold_Z$Threshold,
  function(u) sum(stdresidZ > u, na.rm = TRUE)
)

threshold_Z$Persentase_Ekstrem <-
  threshold_Z$Jumlah_Ekstrem / length(stdresidZ) * 100

# PT Asuransi ABC
threshold_P <- data.frame(
  Persentil = persentil * 100,
  Threshold = as.numeric(
    quantile(stdresidP, probs = persentil, na.rm = TRUE)
  )
)

threshold_P$Jumlah_Ekstrem <- sapply(
  threshold_P$Threshold,
  function(u) sum(stdresidP > u, na.rm = TRUE)
)

threshold_P$Persentase_Ekstrem <-
  threshold_P$Jumlah_Ekstrem / length(stdresidP) * 100

# ============================================================
# PERHITUNGAN MEAN EXCESS DAN AIC GPD
# ============================================================
# Fungsi AIC GPD
hitung_AIC_GPD <- function(data, threshold) {
  sapply(threshold, function(u) {
    
    fit <- tryCatch(
      fevd(
        data,
        threshold = u,
        type = "GP",
        method = "MLE"
      ),
      error = function(e) NULL
    )
    
    if (is.null(fit)) {
      return(NA_real_)
    }
    
    # Mengambil AIC dari summary fevd
    hasil_summary <- summary(fit, silent = TRUE)
    
    return(as.numeric(hasil_summary$AIC))
  })
}
# PT Asuransi XYZ
threshold_Z$Mean_Excess <- sapply(
  threshold_Z$Threshold,
  function(u) {
    mean(stdresidZ[stdresidZ > u] - u, na.rm = TRUE)
  }
)

threshold_Z$AIC <- hitung_AIC_GPD(
  data = stdresidZ[is.finite(stdresidZ)],
  threshold = threshold_Z$Threshold
)

# PT Asuransi ABC
threshold_P$Mean_Excess <- sapply(
  threshold_P$Threshold,
  function(u) {
    mean(stdresidP[stdresidP > u] - u, na.rm = TRUE)
  }
)

threshold_P$AIC <- hitung_AIC_GPD(
  data = stdresidP[is.finite(stdresidP)],
  threshold = threshold_P$Threshold
)

# ============================================================
# HASIL EVALUASI KANDIDAT THRESHOLD
# ============================================================
threshold_Z
threshold_P

# VALIDASI GPD PADA SELURUH KANDIDAT THRESHOLD
# kandidat_Z = 87.5, 90, 92.5
# kandidat_P = 87.5, 90, 92.5, 95

# 1. Estimasi GPD PT Asuransi XYZ
persentilXYZ <- c(85,87.5, 90, 92.5)
for (i in 1:4) {
  assign(
    paste0("fit_GPD_XYZ_", persentilXYZ[i]),
    fitgpd(
      stdresidZ,
      threshold = threshold_Z$Threshold[threshold_Z$Persentil == persentilXYZ[i]],
      est = "mle"))
}

# 2. Estimasi GPD PT Asuransi ABC
persentilABC <- c(85,87.5, 90, 92.5, 95)
for (i in 1:5) {
  assign(
    paste0("fit_GPD_ABC_", persentilABC[i]),
    fitgpd(
      stdresidP,
      threshold = threshold_P$Threshold[threshold_P$Persentil == persentilABC[i]],
      est = "mle"))
}

# Ringkasan estimasi parameter GPD
fit_GPD_XYZ_85
fit_GPD_XYZ_87.5
fit_GPD_XYZ_90
fit_GPD_XYZ_92.5

fit_GPD_ABC_85
fit_GPD_ABC_87.5
fit_GPD_ABC_90
fit_GPD_ABC_92.5
fit_GPD_ABC_95

# Uji Goodness of Fit GPD - Kolmogorov-Smirnov
# Uji KS PT Asuransi XYZ
hasil_ks_XYZ <- list()
for (i in 1:4) {
  u <- threshold_Z$Threshold[threshold_Z$Persentil == persentilXYZ[i]]
  exceed <- stdresidZ[stdresidZ > u] - u
  fit <- get(paste0("fit_GPD_XYZ_", persentilXYZ[i]))
  
  hasil_ks_XYZ[[i]] <- ks.test(
    exceed, "pgpd",
    xi = fit$param["shape"],
    mu = 0,
    beta = fit$param["scale"])
}

# Uji KS PT Asuransi ABC
hasil_ks_ABC <- list()
for (i in 1:5) {
  u <- threshold_P$Threshold[threshold_P$Persentil == persentilABC[i]]
  exceed <- stdresidP[stdresidP > u] - u
  fit <- get(paste0("fit_GPD_ABC_", persentilABC[i]))
  
  hasil_ks_ABC[[i]] <- ks.test(
    exceed, "pgpd",
    xi = fit$param["shape"],
    mu = 0,
    beta = fit$param["scale"])
}

# 4.3 Ringkasan hasil uji KS
hasil_KS_GPD <- data.frame(
  Perusahaan = c(rep("PT Asuransi XYZ", 4), rep("PT Asuransi ABC", 5)),
  Persentil = c(persentilXYZ, persentilABC),
  Statistik_KS = round(c(
    sapply(hasil_ks_XYZ, function(x) x$statistic),
    sapply(hasil_ks_ABC, function(x) x$statistic)), 4),
  P_Value = round(c(
    sapply(hasil_ks_XYZ, function(x) x$p.value),
    sapply(hasil_ks_ABC, function(x) x$p.value)), 4)
)

hasil_KS_GPD
# Data excess mengikuti distribusi Generalized Pareto Distribution (GPD).

# Fungsi estimasi GPD pada threshold rapat
estimasi_stability <- function(data, kandidat) {
  
  persentil <- sort(unique(c(
    seq(min(kandidat), max(kandidat), by = 0.25),
    kandidat
  )))
  
  threshold <- as.numeric(
    quantile(data, probs = persentil / 100)
  )
  
  hasil <- lapply(seq_along(threshold), function(i) {
    
    u <- threshold[i]
    fit <- tryCatch(
      fitgpd(data, threshold = u, est = "mle"),
      error = function(e) NULL
    )
    
    if (is.null(fit) ||
        !identical(fit$convergence, "successful")) {
      return(NULL)
    }
    
    scale <- as.numeric(fit$param["scale"])
    shape <- as.numeric(fit$param["shape"])
    se_scale <- as.numeric(fit$std.err["scale"])
    se_shape <- as.numeric(fit$std.err["shape"])
    
    data.frame(
      Persentil = persentil[i],
      Threshold = u,
      Scale = scale,
      Scale_Lower = scale - 1.96 * se_scale,
      Scale_Upper = scale + 1.96 * se_scale,
      Shape = shape,
      Shape_Lower = shape - 1.96 * se_shape,
      Shape_Upper = shape + 1.96 * se_shape,
      Kandidat = persentil[i] %in% kandidat
    )
  })
  
  do.call(rbind, Filter(Negate(is.null), hasil))
}

# Estimasi XYZ dan ABC
hasil_stability_XYZ <- estimasi_stability(
  stdresidZ, c(85, 87.5, 90, 92.5)
)

hasil_stability_ABC <- estimasi_stability(
  stdresidP, c(85, 87.5, 90, 92.5, 95)
)
hasil_stability_ABC

# Fungsi visualisasi threshold stability plot
plot_stability <- function(data, nama) {
  
  kandidat <- subset(data, Kandidat)
  
  p_scale <- ggplot(data, aes(Threshold, Scale)) +
    geom_errorbar(
      aes(ymin = Scale_Lower, ymax = Scale_Upper),
      color = "#F4A261", width = 0, linewidth = 0.4
    ) +
    geom_line(color = "#F4A261", linewidth = 0.7) +
    geom_point(color = "#F4A261", size = 1.3) +
    geom_vline(
      data = kandidat,
      aes(xintercept = Threshold),
      color = "#2878B5",
      linetype = "dashed",
      linewidth = 0.5
    ) +
    geom_point(
      data = kandidat,
      color = "#2878B5",
      size = 2.8
    ) +
    labs(
      title = "(a) Scale Parameter",
      x = NULL,
      y = expression(hat(beta)[u])
    ) +
    theme_classic(base_size = 11) +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  
  p_shape <- ggplot(data, aes(Threshold, Shape)) +
    geom_errorbar(
      aes(ymin = Shape_Lower, ymax = Shape_Upper),
      color = "#55B879", width = 0, linewidth = 0.4
    ) +
    geom_line(color = "#55B879", linewidth = 0.7) +
    geom_point(color = "#55B879", size = 1.3) +
    geom_hline(yintercept = 0, linetype = "dotted",
               color = "grey50") +
    geom_vline(
      data = kandidat,
      aes(xintercept = Threshold),
      color = "#2878B5",
      linetype = "dashed",
      linewidth = 0.5
    ) +
    geom_point(
      data = kandidat,
      color = "#2878B5",
      size = 2.8
    ) +
    labs(
      title = "(b) Shape Parameter",
      x = "Threshold (u)",
      y = expression(hat(xi))
    ) +
    theme_classic(base_size = 11) +
    theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  
  grid.arrange(p_scale, p_shape, ncol = 1,
               top = nama)
}

# Visualisasi
plot_stability(
  hasil_stability_XYZ,
  "Threshold Stability Plot PT Asuransi XYZ"
)

plot_stability(
  hasil_stability_ABC,
  "Threshold Stability Plot PT Asuransi ABC"
)

# Hasil estimasi pada kandidat threshold awal
subset(hasil_stability_XYZ, Kandidat)
subset(hasil_stability_ABC, Kandidat)

# Menentukan threshold terpilih
u_Z <- threshold_Z$Threshold[
  threshold_Z$Persentil == 90
]

u_P <- threshold_P$Threshold[
  threshold_P$Persentil == 92.5
]

# Visualisasi POT 
# PT Asuransi XYZ
data_Z <- data.frame(
  Week = as.Date(weeklyZ$Week[-1]),
  Residual = as.numeric(stdresidZ)
)
ggplot(data_Z, aes(x = Week, y = Residual)) +
  geom_line(color = "blue", linewidth = 0.4) +
  geom_point(
    data = subset(data_Z, Residual > u_Z),
    color = "black",
    size = 1.5
  ) +
  geom_hline(
    yintercept = u_Z,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Pengambilan Data Ekstrem PT Asuransi XYZ",
    x = "Tahun",
    y = "Standardized Residual"
  ) +
  scale_x_date(date_labels = "%Y", date_breaks = "1 year") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# PT Asuransi ABC
data_P <- data.frame(
  Week = as.Date(weeklyP$Week[-1]),
  Residual = as.numeric(stdresidP)
)
ggplot(data_P, aes(x = Week, y = Residual)) +
  geom_line(color = "salmon", linewidth = 0.4) +
  geom_point(
    data = subset(data_P, Residual > u_P),
    color = "black",
    size = 1.5
  ) +
  geom_hline(
    yintercept = u_P,
    color = "red",
    linetype = "dashed"
  ) +
  labs(
    title = "Pengambilan Data Ekstrem PT Asuransi ABC",
    x = "Tahun",
    y = "Standardized Residual"
  ) +
  scale_x_date(date_labels = "%Y", date_breaks = "1 year") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

# ============================================================
#        Pembentukan Distribusi Marginal Semi-Parametrik
# ============================================================

# Memisahkan body dan tail
body_Z <- stdresidZ[stdresidZ <= u_Z]
tail_Z <- stdresidZ[stdresidZ > u_Z]

body_P <- stdresidP[stdresidP <= u_P]
tail_P <- stdresidP[stdresidP > u_P]

# Menghitung proporsi body dan tail
p_body_Z <- length(body_Z) / length(stdresidZ)
p_tail_Z <- length(tail_Z) / length(stdresidZ)

p_body_P <- length(body_P) / length(stdresidP)
p_tail_P <- length(tail_P) / length(stdresidP)

# Ringkasan pemisahan body dan tail
hasil_pemisahan <- data.frame(
  Perusahaan = c("XYZ", "ABC"),
  Threshold = c(u_Z, u_P),
  Jumlah_Residual = c(length(stdresidZ), length(stdresidP)),
  Jumlah_Body = c(length(body_Z), length(body_P)),
  Jumlah_Tail = c(length(tail_Z), length(tail_P)),
  Proporsi_Body = c(p_body_Z, p_body_P),
  Proporsi_Tail = c(p_tail_Z, p_tail_P)
)

print(hasil_pemisahan)

# Mengambil parameter GPD pada threshold terpilih
scale_Z <- fit_GPD_XYZ_87.5$param["scale"]
shape_Z <- fit_GPD_XYZ_87.5$param["shape"]
scale_P <- fit_GPD_ABC_87.5$param["scale"]
shape_P <- fit_GPD_ABC_87.5$param["shape"]

# Membentuk fungsi distribusi marginal semi-parametrik
CDF_semi_parametrik <- function(z, data, u, scale, shape) {
  n <- length(data)
  Nu <- sum(data > u)
  hasil <- numeric(length(z))
  
  # Bagian body: empirical CDF
  indeks_body <- z <= u
  hasil[indeks_body] <- vapply(
    z[indeks_body],
    function(nilai) {
      sum(data <= nilai) / n
    },
    numeric(1)
  )
  
  # Bagian tail: GPD
  indeks_tail <- z > u
  excess <- z[indeks_tail] - u
  if (abs(shape) < 1e-8) {
    survival <- exp(-excess / scale)
  } else {
    basis <- 1 + shape * excess / scale
    survival <- ifelse(
      basis > 0,
      basis^(-1 / shape),
      0
    )
  }
  hasil[indeks_tail] <- 1 - (Nu / n) * survival
  return(hasil)
}

# Membentuk distribusi marginal XYZ dan ABC
F_XYZ <- function(z) {
  CDF_semi_parametrik(
    z = z,
    data = stdresidZ,
    u = u_Z,
    scale = scale_Z,
    shape = shape_Z
  )
}

F_ABC <- function(z) {
  CDF_semi_parametrik(
    z = z,
    data = stdresidP,
    u = u_P,
    scale = scale_P,
    shape = shape_P
  )
}

# ============================================================
#                Validasi distribusi marginal
# ============================================================
validasi_CDF <- function(F, data, u, nama) {
  grid <- seq(min(data) - 1, max(data) + 5, length.out = 5000)
  Fg <- F(grid)
  eps <- 1e-8
  data.frame(
    Perusahaan = nama,
    F_kiri_u = F(u),                  # dari body
    F_kanan_u = F(u + eps),           # dari GPD
    kontinu_di_u = abs(F(u + eps) - F(u)) < 1e-6,
    monoton = all(diff(Fg) >= -1e-12),
    dalam_0_1 = all(Fg >= 0 & Fg <= 1),
    F_di_maks_data = F(max(data)),
    selisih_maks_dgn_ECDF = max(abs(F(sort(data)) - ecdf(data)(sort(data))))
  )
}

rbind(validasi_CDF(F_XYZ, stdresidZ, u_Z, "XYZ"),
      validasi_CDF(F_ABC, stdresidP, u_P, "ABC"))

#  Menentukan proporsi body dan tail
p_tail_Z <- length(tail_Z) / length(stdresidZ)
p_tail_P <- length(tail_P) / length(stdresidP)

#  Membentuk fungsi simulasi standardized residual semi-parametrik
simulasi_residual_semi <- function(H, body, u, scale, shape, p_tail) {
  
  # Menentukan posisi residual yang berasal dari tail
  indeks_tail <- runif(H) < p_tail
  
  # Menyiapkan vektor residual hasil simulasi
  residual_baru <- numeric(H)
  
  # Resampling residual pada bagian body
  jumlah_body <- sum(!indeks_tail)
  residual_baru[!indeks_tail] <- sample(
    body,
    size = jumlah_body,
    replace = TRUE
  )
  
  # Membangkitkan excess baru dari distribusi GPD
  jumlah_tail <- sum(indeks_tail)
  U <- runif(jumlah_tail)
  
  if (abs(shape) < 1e-8) {
    excess_baru <- -scale * log(1 - U)
  } else {
    excess_baru <- (scale / shape) *
      ((1 - U)^(-shape) - 1)
  }
  
  # Mengembalikan excess menjadi residual pada bagian tail
  residual_baru[indeks_tail] <- u + excess_baru
  return(residual_baru)
}

# ============================================================
#         Winsorization LOWER TAIL PADA POOL BODY
# ============================================================

# Menentukan persentil Winsorization
alpha_winsor <- 0.01

# Menentukan batas Winsorization dari body residual asli
batas_winsor_Z <- as.numeric(
  quantile(body_Z, probs = alpha_winsor)
)

batas_winsor_P <- as.numeric(
  quantile(body_P, probs = alpha_winsor)
)

# Winsorization hanya pada lower tail body
body_Z_winsor <- pmax(body_Z, batas_winsor_Z)
body_P_winsor <- pmax(body_P, batas_winsor_P)

# Upper tail tetap menggunakan residual asli
tail_Z_winsor <- tail_Z
tail_P_winsor <- tail_P

# Pemeriksaan hasil Winsorization
hasil_winsor <- data.frame(
  Perusahaan = c("XYZ", "ABC"),
  Alpha = alpha_winsor,
  Batas_Winsor = c(batas_winsor_Z, batas_winsor_P),
  Minimum_Body_Asli = c(min(body_Z), min(body_P)),
  Minimum_Body_Winsor = c(
    min(body_Z_winsor),
    min(body_P_winsor)
  ),
  Jumlah_Body_Asli = c(length(body_Z), length(body_P)),
  Jumlah_Body_Berubah = c(
    sum(body_Z < batas_winsor_Z),
    sum(body_P < batas_winsor_P)
  ),
  Jumlah_Tail = c(length(tail_Z), length(tail_P))
)

print(hasil_winsor)

# ============================================================
#               SIMULASI STANDARDIZED RESIDUAL
# ============================================================

# Horizon dan jumlah simulasi
horizon <- c(52, 104, 156)
jumlah_simulasi <- 10000

nama_horizon <- paste0(horizon, "_minggu")

# Proporsi tail tetap dari residual historis asli
p_tail_Z <- length(tail_Z) / length(stdresidZ)
p_tail_P <- length(tail_P) / length(stdresidP)

# Fungsi untuk membangkitkan 10.000 lintasan sepanjang horizon maksimum,
# kemudian mengambil bagian awal lintasan untuk setiap horizon.
simulasi_residual_konsisten <- function(
    body, u, scale, shape, p_tail,
    horizon = c(52, 104, 156),
    jumlah_simulasi = 10000
) {
  
  H_max <- max(horizon)
  
  # Bangkitkan seluruh lintasan sekali saja sepanjang horizon maksimum
  simulasi_penuh <- replicate(
    jumlah_simulasi,
    simulasi_residual_semi(
      H = H_max,
      body = body,
      u = u,
      scale = scale,
      shape = shape,
      p_tail = p_tail
    )
  )
  
  # Potong lintasan yang sama sesuai masing-masing horizon
  hasil <- lapply(horizon, function(H) {
    simulasi_penuh[seq_len(H), , drop = FALSE]
  })
  
  names(hasil) <- paste0(horizon, "_minggu")
  
  return(hasil)
}

# ------------------------------------------------------------
# SIMULASI BASELINE
# ------------------------------------------------------------

set.seed(123)
simulasi_XYZ_Baseline <- simulasi_residual_konsisten(
  body = body_Z,
  u = u_Z,
  scale = scale_Z,
  shape = shape_Z,
  p_tail = p_tail_Z,
  horizon = horizon,
  jumlah_simulasi = jumlah_simulasi
)

set.seed(123)
simulasi_ABC_Baseline <- simulasi_residual_konsisten(
  body = body_P,
  u = u_P,
  scale = scale_P,
  shape = shape_P,
  p_tail = p_tail_P,
  horizon = horizon,
  jumlah_simulasi = jumlah_simulasi
)


# ------------------------------------------------------------
# SIMULASI WINSORIZATION
# ------------------------------------------------------------

set.seed(123)
simulasi_XYZ_winsor <- simulasi_residual_konsisten(
  body = body_Z_winsor,
  u = u_Z,
  scale = scale_Z,
  shape = shape_Z,
  p_tail = p_tail_Z,
  horizon = horizon,
  jumlah_simulasi = jumlah_simulasi
)

set.seed(123)
simulasi_ABC_winsor <- simulasi_residual_konsisten(
  body = body_P_winsor,
  u = u_P,
  scale = scale_P,
  shape = shape_P,
  p_tail = p_tail_P,
  horizon = horizon,
  jumlah_simulasi = jumlah_simulasi
)


# ------------------------------------------------------------
# PEMERIKSAAN DIMENSI DAN KONSISTENSI SIMULASI RESIDUAL
# ------------------------------------------------------------

lapply(simulasi_XYZ_Baseline, dim)
lapply(simulasi_XYZ_winsor, dim)

lapply(simulasi_ABC_Baseline, dim)
lapply(simulasi_ABC_winsor, dim)

# Fungsi validasi: bagian awal lintasan harus identik antarhorizon
validasi_prefix <- function(simulasi) {
  
  data.frame(
    Perbandingan = c(
      "52 minggu vs 104 minggu",
      "52 minggu vs 156 minggu",
      "104 minggu vs 156 minggu"
    ),
    Konsisten = c(
      isTRUE(all.equal(
        simulasi[["52_minggu"]],
        simulasi[["104_minggu"]][1:52, , drop = FALSE],
        tolerance = 0
      )),
      isTRUE(all.equal(
        simulasi[["52_minggu"]],
        simulasi[["156_minggu"]][1:52, , drop = FALSE],
        tolerance = 0
      )),
      isTRUE(all.equal(
        simulasi[["104_minggu"]],
        simulasi[["156_minggu"]][1:104, , drop = FALSE],
        tolerance = 0
      ))
    )
  )
}

validasi_residual_XYZ_Baseline <- validasi_prefix(
  simulasi_XYZ_Baseline
)
validasi_residual_XYZ_winsor <- validasi_prefix(
  simulasi_XYZ_winsor
)
validasi_residual_ABC_Baseline <- validasi_prefix(
  simulasi_ABC_Baseline
)
validasi_residual_ABC_winsor <- validasi_prefix(
  simulasi_ABC_winsor
)

validasi_residual_XYZ_Baseline
validasi_residual_XYZ_winsor
validasi_residual_ABC_Baseline
validasi_residual_ABC_winsor

# ============================================================
# EVALUASI DISTRIBUSI STANDARDIZED RESIDUAL
# ============================================================
ringkasan_simulasi <- function(data) {
  c(
    Mean = mean(data),
    Variance = var(as.vector(data)),
    SD = sd(as.vector(data)),
    Minimum = min(data),
    Maximum = max(data)
  )
}

# XYZ
ringkasan_XYZ_Baseline <- lapply(
  simulasi_XYZ_Baseline,
  ringkasan_simulasi
)

ringkasan_XYZ_winsor <- lapply(
  simulasi_XYZ_winsor,
  ringkasan_simulasi
)

# ABC
ringkasan_ABC_Baseline <- lapply(
  simulasi_ABC_Baseline,
  ringkasan_simulasi
)

ringkasan_ABC_winsor <- lapply(
  simulasi_ABC_winsor,
  ringkasan_simulasi
)

ringkasan_XYZ_Baseline
ringkasan_XYZ_winsor
ringkasan_ABC_Baseline
ringkasan_ABC_winsor

# ============================================================
#             STOCHASTIC FORECASTING ARIMA-GARCH
# ============================================================
library(rugarch)

# Fungsi forecasting GARCH menggunakan simulasi residual
forecast_GARCH <- function(fit, simulasi_residual, jumlah_simulasi) {
  hasil <- list()
  for (nama_horizon in names(simulasi_residual)) {
    H <- as.integer(sub("_minggu", "", nama_horizon))
    hasil[[nama_horizon]] <- ugarchsim(
      fit,
      n.sim = H,
      n.start = 0,
      m.sim = jumlah_simulasi,
      startMethod = "sample",
      custom.dist = list(
        name = "sample",
        distfit = simulasi_residual[[nama_horizon]]
      )
    )
  }
  return(hasil)
}

# Fungsi ekstraksi komponen hasil simulasi GARCH
ekstrak_GARCH <- function(hasil) {
  list(
    seriesSim = lapply(hasil, function(x) x@simulation$seriesSim),
    sigmaSim = lapply(hasil, function(x) x@simulation$sigmaSim),
    residSim = lapply(hasil, function(x) x@simulation$residSim)
  )
}

# Fungsi inverse differencing (d = 1)
inverse_differencing <- function(data_simulasi, nilai_terakhir) {
  hasil <- apply(data_simulasi, 2, cumsum)
  sweep(hasil, 2, nilai_terakhir, "+")
}

# Nilai terakhir data Box-Cox sebelum differencing
last_BC_XYZ <- tail(weeklyZ$BCClaim, 1)
last_BC_ABC <- tail(weeklyP$BCClaim, 1)

# Forecasting Baseline
set.seed(21)
hasil_GARCH_XYZ_Baseline <- forecast_GARCH(
  fit = fitXYZ,
  simulasi_residual = simulasi_XYZ_Baseline,
  jumlah_simulasi = jumlah_simulasi
)

set.seed(21)
hasil_GARCH_ABC_Baseline <- forecast_GARCH(
  fit = fitABC,
  simulasi_residual = simulasi_ABC_Baseline,
  jumlah_simulasi = jumlah_simulasi
)

# Forecasting Winsorization
set.seed(21)
hasil_GARCH_XYZ_winsor <- forecast_GARCH(
  fit = fitXYZ,
  simulasi_residual = simulasi_XYZ_winsor,
  jumlah_simulasi = jumlah_simulasi
)

set.seed(21)
hasil_GARCH_ABC_winsor <- forecast_GARCH(
  fit = fitABC,
  simulasi_residual = simulasi_ABC_winsor,
  jumlah_simulasi = jumlah_simulasi
)

# Ekstraksi komponen GARCH
komponen_GARCH_XYZ_Baseline <- ekstrak_GARCH(
  hasil_GARCH_XYZ_Baseline)

komponen_GARCH_ABC_Baseline <- ekstrak_GARCH(
  hasil_GARCH_ABC_Baseline)

komponen_GARCH_XYZ_winsor <- ekstrak_GARCH(
  hasil_GARCH_XYZ_winsor)

komponen_GARCH_ABC_winsor <- ekstrak_GARCH(
  hasil_GARCH_ABC_winsor)

# Pemeriksaan dimensi hasil forecasting
lapply(komponen_GARCH_XYZ_Baseline$seriesSim, dim)
lapply(komponen_GARCH_XYZ_winsor$seriesSim, dim)

lapply(komponen_GARCH_ABC_Baseline$seriesSim, dim)
lapply(komponen_GARCH_ABC_winsor$seriesSim, dim)

# ------------------------------------------------------------
# VALIDASI KONSISTENSI HASIL FORECASTING GARCH ANTARHORIZON
# ------------------------------------------------------------
validasi_prefix_GARCH <- function(series_sim) {
  
  data.frame(
    Perbandingan = c(
      "52 minggu vs 104 minggu",
      "52 minggu vs 156 minggu",
      "104 minggu vs 156 minggu"
    ),
    Konsisten = c(
      isTRUE(all.equal(
        series_sim[["52_minggu"]],
        series_sim[["104_minggu"]][1:52, , drop = FALSE],
        tolerance = 1e-10
      )),
      isTRUE(all.equal(
        series_sim[["52_minggu"]],
        series_sim[["156_minggu"]][1:52, , drop = FALSE],
        tolerance = 1e-10
      )),
      isTRUE(all.equal(
        series_sim[["104_minggu"]],
        series_sim[["156_minggu"]][1:104, , drop = FALSE],
        tolerance = 1e-10
      ))
    )
  )
}

validasi_GARCH_XYZ_Baseline <- validasi_prefix_GARCH(
  komponen_GARCH_XYZ_Baseline$seriesSim
)
validasi_GARCH_ABC_Baseline <- validasi_prefix_GARCH(
  komponen_GARCH_ABC_Baseline$seriesSim
)
validasi_GARCH_XYZ_winsor <- validasi_prefix_GARCH(
  komponen_GARCH_XYZ_winsor$seriesSim
)
validasi_GARCH_ABC_winsor <- validasi_prefix_GARCH(
  komponen_GARCH_ABC_winsor$seriesSim
)

validasi_GARCH_XYZ_Baseline
validasi_GARCH_ABC_Baseline
validasi_GARCH_XYZ_winsor
validasi_GARCH_ABC_winsor

# ============================================================
#                      INVERSE DIFFERENCING
# ===========================================================
# XYZ Baseline
hasil_BC_XYZ_Baseline <- lapply(
  komponen_GARCH_XYZ_Baseline$seriesSim,
  inverse_differencing,
  nilai_terakhir = last_BC_XYZ
)
# XYZ winsor
hasil_BC_XYZ_winsor <- lapply(
  komponen_GARCH_XYZ_winsor$seriesSim,
  inverse_differencing,
  nilai_terakhir = last_BC_XYZ
)

# ABC Baseline
hasil_BC_ABC_Baseline <- lapply(
  komponen_GARCH_ABC_Baseline$seriesSim,
  inverse_differencing,
  nilai_terakhir = last_BC_ABC
)
# ABC winsor
hasil_BC_ABC_winsor <- lapply(
  komponen_GARCH_ABC_winsor$seriesSim,
  inverse_differencing,
  nilai_terakhir = last_BC_ABC
)

# ============================================================
#            PEMERIKSAAN DOMAIN INVERSE BOX-COX
# ============================================================

# Fungsi pemeriksaan domain sebelum pembatasan nol
cek_validitas_BC <- function(data, perusahaan, lambda) {
  if (perusahaan == "XYZ") {
    # Domain inverse Box-Cox
    valid_domain <- is.finite(data) &
      (1 + lambda * data > 0)
    
    # Klaim negatif setelah inverse Box-Cox
    klaim_negatif <- valid_domain & (data < 0)
    
  } else {
    
    # ABC tidak menggunakan shift
    valid_domain <- is.finite(data) &
      (1 + lambda * data > 0)
    
    klaim_negatif <- rep(FALSE, length(data))
  }
  
  total <- length(data)
  
  jalur_valid_domain <- apply(
    valid_domain,
    2,
    all
  )
  
  data.frame(
    Total_Observasi = total,
    Observasi_Di_Luar_Domain = sum(!valid_domain),
    Persentase_Di_Luar_Domain =
      mean(!valid_domain) * 100,
    Klaim_Negatif_Terdefinisi = sum(klaim_negatif),
    Total_Jalur = ncol(data),
    Jalur_Tanpa_Pelanggaran_Domain =
      sum(jalur_valid_domain),
    Jalur_Dengan_Pelanggaran_Domain =
      sum(!jalur_valid_domain),
    Persentase_Jalur_Tidak_Valid =
      mean(!jalur_valid_domain) * 100
  )
}

# Pemeriksaan XYZ
validitas_XYZ_Baseline <- Map(
  function(x) cek_validitas_BC(
    x, "XYZ", lambda_Z
  ),
  hasil_BC_XYZ_Baseline
)

validitas_XYZ_winsor <- Map(
  function(x) cek_validitas_BC(
    x, "XYZ", lambda_Z
  ),
  hasil_BC_XYZ_winsor
)

# Pemeriksaan ABC
validitas_ABC_Baseline <- Map(
  function(x) cek_validitas_BC(
    x, "ABC", lambda_P
  ),
  hasil_BC_ABC_Baseline
)

validitas_ABC_winsor <- Map(
  function(x) cek_validitas_BC(
    x, "ABC", lambda_P
  ),
  hasil_BC_ABC_winsor
)


# Menampilkan hasil validitas sebelum floor
validitas_XYZ_Baseline
validitas_XYZ_winsor

validitas_ABC_Baseline
validitas_ABC_winsor

# ============================================================
#            INVERSE BOX-COX DENGAN PEMBATASAN NOL
# ============================================================
inverse_boxcox_floor0 <- function(data, lambda,
                                  shifted = FALSE) {
  
  # Pastikan semua nilai hasil inverse differencing finite
  if (any(!is.finite(data))) {
    stop(
      "Terdapat NA/NaN/Inf pada data. Periksa hasil inverse differencing terlebih dahulu."
    )
  }
  
  # Domain inverse Box-Cox
  valid_domain <- (1 + lambda * data) > 0
  
  # Siapkan matriks hasil
  hasil <- matrix(
    0,
    nrow = nrow(data),
    ncol = ncol(data)
  )
  
  # Inverse Box-Cox hanya untuk nilai dalam domain
  if (shifted) {
    
    # XYZ: Box-Cox dengan shift +1
    hasil_valid <- (
      1 + lambda * data[valid_domain]
    )^(1 / lambda) - 1
    
  } else {
    
    # ABC: Box-Cox tanpa shift
    hasil_valid <- (
      1 + lambda * data[valid_domain]
    )^(1 / lambda)
  }
  
  # Pembatasan klaim negatif menjadi nol
  hasil[valid_domain] <- pmax(hasil_valid, 0)
  
  # Nilai di luar domain tetap nol
  hasil
}

# ============================================================
#       INVERSE BOX-COX Baseline DAN Winsorization
# ============================================================
# XYZ Baseline
hasil_claim_XYZ_Baseline_floor0 <- lapply(
  hasil_BC_XYZ_Baseline,
  inverse_boxcox_floor0,
  lambda = lambda_Z,
  shifted = TRUE
)

# XYZ Winsorization
hasil_claim_XYZ_winsor_floor0 <- lapply(
  hasil_BC_XYZ_winsor,
  inverse_boxcox_floor0,
  lambda = lambda_Z,
  shifted = TRUE
)

# ABC Baseline
hasil_claim_ABC_Baseline_floor0 <- lapply(
  hasil_BC_ABC_Baseline,
  inverse_boxcox_floor0,
  lambda = lambda_P,
  shifted = FALSE
)

# ABC Winsorization
hasil_claim_ABC_winsor_floor0 <- lapply(
  hasil_BC_ABC_winsor,
  inverse_boxcox_floor0,
  lambda = lambda_P,
  shifted = FALSE
)

# ============================================================
#           EVALUASI HASIL PEMBATASAN NOL
# ============================================================

# Fungsi evaluasi penyesuaian nol
evaluasi_floor0 <- function(data_BC, data_claim,
                            perusahaan, lambda) {
  
  # Identifikasi domain inverse Box-Cox
  valid_domain <- (1 + lambda * data_BC) > 0
  
  # Identifikasi nilai yang dipetakan menjadi nol
  if (perusahaan == "XYZ") {
    
    # XYZ: nilai negatif yang masih terdefinisi
    klaim_negatif <- valid_domain & (data_BC < 0)
    
    jumlah_dipetakan_nol <-
      sum(!valid_domain) + sum(klaim_negatif)
    
  } else {
    
    # ABC: hanya nilai di luar domain
    jumlah_dipetakan_nol <- sum(!valid_domain)
  }
  
  data.frame(
    Total_Observasi = length(data_BC),
    Observasi_Di_Luar_Domain = sum(!valid_domain),
    Jumlah_Dipetakan_Nol = jumlah_dipetakan_nol,
    Persentase_Dipetakan_Nol =
      jumlah_dipetakan_nol / length(data_BC) * 100,
    Jumlah_Klaim_Nol_Hasil = sum(data_claim == 0),
    Persentase_Klaim_Nol_Hasil =
      mean(data_claim == 0) * 100,
    Mean_Klaim = mean(data_claim),
    Varians_Klaim = var(as.vector(data_claim)),
    SD_Klaim = sd(as.vector(data_claim)),
    Minimum_Klaim = min(data_claim),
    Maksimum_Klaim = max(data_claim)
  )
}

# EVALUASI XYZ Baseline
evaluasi_XYZ_Baseline <- Map(
  function(bc, claim) {
    evaluasi_floor0(
      bc, claim, "XYZ", lambda_Z
    )
  },
  hasil_BC_XYZ_Baseline,
  hasil_claim_XYZ_Baseline_floor0
)


# EVALUASI XYZ Winsorization
evaluasi_XYZ_winsor <- Map(
  function(bc, claim) {
    evaluasi_floor0(
      bc, claim, "XYZ", lambda_Z
    )
  },
  hasil_BC_XYZ_winsor,
  hasil_claim_XYZ_winsor_floor0
)

# ------------------------------------------------------------
# EVALUASI ABC Baseline
# ------------------------------------------------------------

evaluasi_ABC_Baseline <- Map(
  function(bc, claim) {
    evaluasi_floor0(
      bc, claim, "ABC", lambda_P
    )
  },
  hasil_BC_ABC_Baseline,
  hasil_claim_ABC_Baseline_floor0
)


# EVALUASI ABC Winsorization
evaluasi_ABC_winsor <- Map(
  function(bc, claim) {
    evaluasi_floor0(
      bc, claim, "ABC", lambda_P
    )
  },
  hasil_BC_ABC_winsor,
  hasil_claim_ABC_winsor_floor0
)
# ============================================================
# MENAMPILKAN HASIL AKHIR
# ============================================================
# XYZ
evaluasi_XYZ_Baseline
evaluasi_XYZ_winsor
# ABC
evaluasi_ABC_Baseline
evaluasi_ABC_winsor


# ============================================================
#      PERHITUNGAN VaR DAN T_VaR WEEKLY AGGREGATE CLAIM
# ============================================================
tingkat_kepercayaan <- c(0.90, 0.95, 0.99)
hitung_VaR_TVaR <- function(data, perusahaan, skenario, horizon) {
  
  # Menggabungkan seluruh minggu dan lintasan simulasi
  klaim <- as.vector(data)
  
  # Menghilangkan nilai NA, NaN, dan Inf jika ada
  klaim <- klaim[is.finite(klaim)]
  hasil <- lapply(tingkat_kepercayaan, function(p) {
    
    # Menghitung Value at Risk
    nilai_VaR <- as.numeric(
      quantile(
        klaim,
        probs = p,
        na.rm = TRUE,
        type = 7
      )
    )
    
    # Mengambil klaim yang melampaui VaR
    klaim_ekstrem <- klaim[klaim > nilai_VaR]
    
    # Menghitung Tail Value at Risk
    nilai_TVaR <- mean(klaim_ekstrem)
    
    data.frame(
      Perusahaan = perusahaan,
      Skenario = skenario,
      Horizon = horizon,
      Tingkat_Kepercayaan = p,
      VaR = nilai_VaR,
      T_VaR = nilai_TVaR,
      Jumlah_Observasi = length(klaim),
      Jumlah_Ekor = length(klaim_ekstrem)
    )
  })
  
  do.call(rbind, hasil)
}

# ============================
# XYZ - Baseline + FLOOR 0
# ============================
hasil_VaR_TVaR_XYZ_Baseline <- do.call(
  rbind,
  Map(
    function(data, nama) {
      hitung_VaR_TVaR(
        data,
        perusahaan = "XYZ",
        skenario = "Baseline + Floor 0",
        horizon = nama
      )
    },
    hasil_claim_XYZ_Baseline_floor0,
    names(hasil_claim_XYZ_Baseline_floor0)
  )
)

# ===================================
# XYZ - Winsorization 1% + FLOOR 0
# ===================================
hasil_VaR_TVaR_XYZ_winsor <- do.call(
  rbind,
  Map(
    function(data, nama) {
      hitung_VaR_TVaR(
        data,
        perusahaan = "XYZ",
        skenario = "Winsor 1% + Floor 0",
        horizon = nama
      )
    },
    hasil_claim_XYZ_winsor_floor0,
    names(hasil_claim_XYZ_winsor_floor0)
  )
)

# ==========================
# ABC - Baseline + FLOOR 0
# ==========================
hasil_VaR_TVaR_ABC_Baseline <- do.call(
  rbind,
  Map(
    function(data, nama) {
      hitung_VaR_TVaR(
        data,
        perusahaan = "ABC",
        skenario = "Baseline + Floor 0",
        horizon = nama
      )
    },
    hasil_claim_ABC_Baseline_floor0,
    names(hasil_claim_ABC_Baseline_floor0)
  )
)


# ==================================
# ABC - Winsorization 1% + FLOOR 0
# ==================================
hasil_VaR_TVaR_ABC_winsor <- do.call(
  rbind,
  Map(
    function(data, nama) {
      hitung_VaR_TVaR(
        data,
        perusahaan = "ABC",
        skenario = "Winsor 1% + Floor 0",
        horizon = nama
      )
    },
    hasil_claim_ABC_winsor_floor0,
    names(hasil_claim_ABC_winsor_floor0)
  )
)


# =============================
# GABUNGKAN SELURUH HASIL
# =============================
hasil_VaR_TVaR <- do.call(
  rbind,
  list(
    hasil_VaR_TVaR_XYZ_Baseline,
    hasil_VaR_TVaR_XYZ_winsor,
    hasil_VaR_TVaR_ABC_Baseline,
    hasil_VaR_TVaR_ABC_winsor
  )
)

# Reset nama baris
rownames(hasil_VaR_TVaR) <- NULL

# =============================
# TABEL HASIL VaR DAN T_VaR
# =============================
hasil_VaR_TVaR_ringkas <- hasil_VaR_TVaR[, c(
  "Perusahaan",
  "Skenario",
  "Horizon",
  "Tingkat_Kepercayaan",
  "VaR",
  "T_VaR"
)]

# Reset nama baris tabel ringkas
rownames(hasil_VaR_TVaR_ringkas) <- NULL

# Format rupiah
hasil_VaR_TVaR_ringkas$VaR <- paste0(
  "Rp ",
  format(
    round(as.numeric(hasil_VaR_TVaR_ringkas$VaR), 2),
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
)

hasil_VaR_TVaR_ringkas$T_VaR <- paste0(
  "Rp ",
  format(
    round(as.numeric(hasil_VaR_TVaR_ringkas$T_VaR), 2),
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
)

# Tampilkan hasil
hasil_VaR_TVaR_ringkas

# ============================================================
# STEP 16. PREMI MINGGUAN (EXPECTED VALUE PRINCIPLE), PER MINGGU
# STEP 17. NET LOSS MINGGUAN DAN PARAMETER PROSES SURPLUS
# Dua skenario: Baseline dan Winsorisasi 1%
# ============================================================
# ------------------------------------------------------------
# A. Klaim simulasi kedua skenario
# ------------------------------------------------------------
klaim_simulasi <- list(
  Baseline = list(XYZ = hasil_claim_XYZ_Baseline_floor0,
                  ABC = hasil_claim_ABC_Baseline_floor0),
  Winsor   = list(XYZ = hasil_claim_XYZ_winsor_floor0,
                  ABC = hasil_claim_ABC_winsor_floor0)
)

klaim_historis <- list(
  XYZ = weeklyZ$TotalClaim,
  ABC = weeklyP$TotalClaim
)

sumber_premi <- "per_skenario"
pemeriksaan_klaim <- do.call(rbind, lapply(names(klaim_simulasi), function(s) {
  do.call(rbind, lapply(names(klaim_simulasi[[s]]), function(p) {
    L <- klaim_simulasi[[s]][[p]]
    Y_max <- L[[length(L)]]
    do.call(rbind, lapply(names(L), function(h) {
      Y <- L[[h]]
      data.frame(Skenario = s, Perusahaan = p, Horizon = h,
                 Baris = nrow(Y), Kolom = ncol(Y),
                 Ada_Tidak_Finite = any(!is.finite(Y)),
                 Ada_Negatif = any(Y < 0),
                 Potongan_Konsisten = identical(Y, Y_max[seq_len(nrow(Y)), , drop = FALSE]))
    }))
  }))
}))
print(pemeriksaan_klaim)

# ------------------------------------------------------------
# B. Parameter
# ------------------------------------------------------------
rho <- c(0.15, 0.20)

# BI Rate 6% (RDG BI November 2026), dikonversi ke mingguan majemuk
BI_rate <- 0.06
r_minggu <- (1 + BI_rate)^(1 / 52) - 1
c(r_minggu_persen = 100 * r_minggu,
  cek_tahunan_persen = 100 * ((1 + r_minggu)^52 - 1))

k_modal <- c(5, 10, 15, 20, 26, 52, 78, 104)

# ------------------------------------------------------------
# C. E[Y_i] per minggu (dari horizon terpanjang) dan SE Monte Carlo
# ------------------------------------------------------------
EY_mingguan <- lapply(klaim_simulasi, function(L_s) {
  lapply(L_s, function(L) {
    Y <- L[[length(L)]]
    data.frame(Minggu = seq_len(nrow(Y)),
               EY = rowMeans(Y),
               SE = apply(Y, 1, sd) / sqrt(ncol(Y)))
  })
})

# ------------------------------------------------------------
# D. STEP 16: premi per minggu Z_i = (1 + rho) * E[Y_i]
# ------------------------------------------------------------
nama <- function(x) setNames(x, x)

premi_mingguan <- lapply(nama(names(klaim_simulasi)), function(s) {
  s_premi <- if (sumber_premi == "per_skenario") s else sumber_premi
  lapply(nama(names(klaim_simulasi[[s]])), function(p) {
    lapply(setNames(rho, paste0("rho_", rho)), function(r) {
      (1 + r) * EY_mingguan[[s_premi]][[p]]$EY
    })
  })
})

# Premi minggu 1..h untuk horizon h
ambil_premi <- function(s, p, h, r) {
  n_h <- nrow(klaim_simulasi[[s]][[p]][[h]])
  premi_mingguan[[s]][[p]][[paste0("rho_", r)]][seq_len(n_h)]
}

# Premi minggu pertama, dasar modal awal x = k * Z_1
premi_dasar <- function(s, p, r) premi_mingguan[[s]][[p]][[paste0("rho_", r)]][1]

# Ringkasan premi per horizon
tabel_premi <- do.call(rbind, lapply(names(klaim_simulasi), function(s) {
  s_premi <- if (sumber_premi == "per_skenario") s else sumber_premi
  do.call(rbind, lapply(names(klaim_simulasi[[s]]), function(p) {
    do.call(rbind, lapply(rho, function(r) {
      do.call(rbind, lapply(names(klaim_simulasi[[s]][[p]]), function(h) {
        Z  <- ambil_premi(s, p, h, r)
        ey <- EY_mingguan[[s_premi]][[p]][seq_along(Z), ]
        data.frame(Skenario = s, Perusahaan = p, rho = r, Horizon = h,
                   Sumber_EY = s_premi,
                   Premi_minggu1_juta = Z[1] / 1e6,
                   Premi_rata2_juta = mean(Z) / 1e6,
                   Premi_minggu_akhir_juta = tail(Z, 1) / 1e6,
                   SE_EY_maks_persen = max(100 * ey$SE / ey$EY),
                   Rata2_Historis_52_juta = mean(tail(klaim_historis[[p]], 52)) / 1e6)
      }))
    }))
  }))
}))
print(tabel_premi, digits = 4)

# Tabel premi per minggu (156 minggu), semua skenario, perusahaan, dan rho
tabel_premi_mingguan <- do.call(rbind, lapply(names(premi_mingguan), function(s) {
  s_premi <- if (sumber_premi == "per_skenario") s else sumber_premi
  do.call(rbind, lapply(names(premi_mingguan[[s]]), function(p) {
    data.frame(
      Skenario   = s,
      Perusahaan = p,
      Minggu     = EY_mingguan[[s_premi]][[p]]$Minggu,
      EY_juta    = EY_mingguan[[s_premi]][[p]]$EY / 1e6,
      Premi_rho_15 = premi_mingguan[[s]][[p]][["rho_0.15"]] / 1e6,
      Premi_rho_20 = premi_mingguan[[s]][[p]][["rho_0.2"]] / 1e6
    )
  }))
}))

folder <- "D:/1. Tugas Akhir/Data"
save(
  tabel_premi_mingguan,
  file = file.path(folder, "Tabel Premi Mingguan.RData")
)

# ------------------------------------------------------------
# E. STEP 17: net loss X_ij = Y_ij - Z_i
# ------------------------------------------------------------
net_loss <- lapply(nama(names(klaim_simulasi)), function(s) {
  lapply(nama(names(klaim_simulasi[[s]])), function(p) {
    lapply(setNames(rho, paste0("rho_", rho)), function(r) {
      lapply(nama(names(klaim_simulasi[[s]][[p]])), function(h) {
        klaim_simulasi[[s]][[p]][[h]] - ambil_premi(s, p, h, r)
      })
    })
  })
})
net_loss

# ------------------------------------------------------------
# F. Ringkasan net loss
# ------------------------------------------------------------
tabel_net_loss <- do.call(rbind, lapply(names(net_loss), function(s) {
  do.call(rbind, lapply(names(net_loss[[s]]), function(p) {
    do.call(rbind, lapply(rho, function(r) {
      do.call(rbind, lapply(names(net_loss[[s]][[p]][[paste0("rho_", r)]]), function(h) {
        X <- net_loss[[s]][[p]][[paste0("rho_", r)]][[h]]
        Y <- klaim_simulasi[[s]][[p]][[h]]
        q <- quantile(X, c(0.05, 0.50, 0.95, 0.99))
        data.frame(
          Skenario = s, Perusahaan = p, rho = r, Horizon = h,
          Ada_Tidak_Finite = any(!is.finite(X)),
          Mean_X_juta = mean(X) / 1e6,
          Cek_Mean = isTRUE(all.equal(rowMeans(X), rowMeans(Y) - ambil_premi(s, p, h, r))),
          Persen_Minggu_X_Positif = 100 * mean(X > 0),
          Persen_Lintasan_Rata2_Rugi = 100 * mean(colMeans(X) > 0),
          Q05_juta = q[1] / 1e6, Median_juta = q[2] / 1e6,
          Q95_juta = q[3] / 1e6, Q99_juta = q[4] / 1e6,
          Maks_juta = max(X) / 1e6,
          row.names = NULL
        )
      }))
    }))
  }))
}))
print(tabel_net_loss, digits = 4)

# ------------------------------------------------------------
# G. Modal awal x = k * Z_1 (sama untuk semua horizon)
# ------------------------------------------------------------
tabel_modal <- do.call(rbind, lapply(names(klaim_simulasi), function(s) {
  do.call(rbind, lapply(names(klaim_simulasi[[s]]), function(p) {
    do.call(rbind, lapply(rho, function(r) {
      data.frame(Skenario = s, Perusahaan = p, rho = r, k = k_modal,
                 Premi_minggu1_juta = premi_dasar(s, p, r) / 1e6,
                 Modal_Awal_miliar = k_modal * premi_dasar(s, p, r) / 1e9)
    }))
  }))
}))
print(tabel_modal, digits = 4)

# ============================================================
# STEP 18. POT-GPD PADA NET LOSS DAN FUNGSI SURVIVAL
# STEP 19. PROBABILITAS RUIN WAKTU HINGGA (ASIMTOTIK WENG DKK.)
# ============================================================
# ------------------------------------------------------------
# A. Fungsi bantu
# ------------------------------------------------------------
# CDF GPD untuk excess y >= 0
pgpd_fn <- function(y, beta, xi) {
  if (abs(xi) < 1e-8) return(1 - exp(-y / beta))
  1 - pmax(1 + xi * y / beta, 0)^(-1 / xi)
}

# Net loss satu kombinasi digabung menjadi satu vektor (seluruh minggu dan lintasan)
ambil_X <- function(s, p, r, h) as.vector(net_loss[[s]][[p]][[paste0("rho_", r)]][[h]])

# Survival POT-GPD untuk nilai x di atas threshold
survival_POT <- function(x, u, beta, xi, p_u) {
  ifelse(x > u, p_u * (1 - pgpd_fn(x - u, beta, xi)), NA)
}

skala_fit <- 1e9

fit_gpd_netloss <- function(X, kuantil) {
  Xs <- X / skala_fit
  u  <- quantile(Xs, kuantil, names = FALSE)
  
  # Percobaan 1: SE dari observed information
  fit <- tryCatch(fitgpd(Xs, threshold = u, est = "mle"), error = function(e) NULL)
  status <- "OK"
  # Percobaan 2: tanpa SE jika matriks informasi singular
  if (is.null(fit)) {
    fit <- tryCatch(fitgpd(Xs, threshold = u, est = "mle", std.err.type = "none"),
                    error = function(e) NULL)
    status <- "Tanpa SE"
  }
  if (is.null(fit)) {
    return(data.frame(kuantil = kuantil, u_juta = u * skala_fit / 1e6,
                      N_u = sum(Xs > u), p_u = mean(Xs > u),
                      beta_juta = NA, xi = NA, SE_xi = NA, Status = "Gagal"))
  }
  
  se_xi <- if (!is.null(fit$var.cov)) sqrt(fit$var.cov[2, 2]) else NA
  data.frame(kuantil = kuantil, u_juta = u * skala_fit / 1e6, N_u = fit$nat,
             p_u = fit$nat / length(Xs),
             beta_juta = unname(fit$param["scale"]) * skala_fit / 1e6,
             xi = unname(fit$param["shape"]),
             SE_xi = se_xi, Status = status)
}

# ------------------------------------------------------------
# B. STEP 18a: stabilitas threshold net loss
# ------------------------------------------------------------
kuantil_kandidat <- c(  0.75, 0.775, 0.80, 0.825, 0.85,
                        0.875, 0.90, 0.925, 0.95, 0.975, 0.99)

stabilitas_netloss <- do.call(rbind, lapply(names(net_loss), function(s) {
  do.call(rbind, lapply(names(net_loss[[s]]), function(p) {
    do.call(rbind, lapply(names(net_loss[[s]][[p]][["rho_0.15"]]), function(h) {
      X <- ambil_X(s, p, 0.15, h)
      cbind(Skenario = s, Perusahaan = p, Horizon = h,
            do.call(rbind, lapply(kuantil_kandidat, function(q) fit_gpd_netloss(X, q))))
    }))
  }))
}))
print(stabilitas_netloss, digits = 4)

stabilitas_netloss_20 <- do.call(rbind, lapply(names(net_loss), function(s) {
  do.call(rbind, lapply(names(net_loss[[s]]), function(p) {
    do.call(rbind, lapply(names(net_loss[[s]][[p]][["rho_0.2"]]), function(h) {
      X <- ambil_X(s, p, 0.2, h)
      cbind(Skenario = s, Perusahaan = p, Horizon = h,
            do.call(rbind, lapply(kuantil_kandidat, function(q) fit_gpd_netloss(X, q))))
    }))
  }))
}))
print(stabilitas_netloss_20, digits = 4)
  
k_min <- min(k_modal)
kuantil_tabel <- c(0.875, 0.90, 0.925, 0.95, 0.975, 0.99)

tabel_u_modal <- do.call(rbind, lapply(c(0.15, 0.20), function(r) {
  stab <- if (r == 0.15) stabilitas_netloss else stabilitas_netloss_20
  d <- stab[stab$kuantil %in% kuantil_tabel, ]
  d$rho <- r
  d$Modal_k5_juta <- mapply(function(s, p) k_min * premi_dasar(s, p, r) / 1e6,
                            d$Skenario, d$Perusahaan)
  d$Modal_di_atas_u <- d$Modal_k5_juta > d$u_juta
  d[, c("Skenario", "Perusahaan", "Horizon", "rho", "kuantil",
        "Modal_k5_juta", "u_juta", "Modal_di_atas_u")]
}))

print(tabel_u_modal, digits = 6)
# Ringkasan: apakah semua kombinasi lolos pada tiap kuantil?
aggregate(Modal_di_atas_u ~ rho + kuantil, data = tabel_u_modal, FUN = all)
# Kombinasi yang gagal
tabel_u_modal[!tabel_u_modal$Modal_di_atas_u, ]

# ------------------------------------------------------------
# STEP 18b: GPD net loss pada threshold terpilih
# ------------------------------------------------------------
kuantil_u <- 0.95

tabel_gpd_netloss <- do.call(rbind, lapply(names(net_loss), function(s) {
  do.call(rbind, lapply(names(net_loss[[s]]), function(p) {
    do.call(rbind, lapply(rho, function(r) {
      do.call(rbind, lapply(names(net_loss[[s]][[p]][[paste0("rho_", r)]]), function(h) {
        X <- ambil_X(s, p, r, h)
        cbind(Skenario = s, Perusahaan = p, rho = r, Horizon = h,
              fit_gpd_netloss(X, kuantil_u))
      }))
    }))
  }))
}))
tabel_gpd_netloss$Syarat_RV <- !is.na(tabel_gpd_netloss$xi) & tabel_gpd_netloss$xi > 0
tabel_gpd_netloss$alpha <- ifelse(tabel_gpd_netloss$Syarat_RV, 1 / tabel_gpd_netloss$xi, NA)
print(tabel_gpd_netloss, digits = 4)

# ------------------------------------------------------------
# F. Plot psi terhadap k per metode
# rho 15% = garis tegas, rho 20% = garis putus-putus
# Warna = horizon. Titik asimtotik > 1 tidak digambar
# ------------------------------------------------------------
plot_ruin <- function(metode = c("asimtotik", "MC")) {
  metode <- match.arg(metode)
  warna <- c("black", "blue", "red")
  label_h <- c("52 minggu", "104 minggu", "156 minggu")
  horizon_urut <- c("52_minggu", "104_minggu", "156_minggu")
  nama_skenario <- c(Baseline = "Baseline", Winsor = "Winsorisasi")
  gaya_rho <- list("0.15" = list(lty = 1, pch = 19),
                   "0.2"  = list(lty = 2, pch = 1))
  
  ambil_psi <- function(d) {
    if (metode == "asimtotik") ifelse(d$asimtotik_berlaku, d$psi_asimtotik, NA) else d$psi_MC
  }
  
  par(mfrow = c(2, 2), oma = c(3, 0, 0, 0), mar = c(4, 4, 3, 1))
  for (s in unique(tabel_ruin$Skenario)) {
    for (p in unique(tabel_ruin$Perusahaan)) {
      d_all <- tabel_ruin[tabel_ruin$Skenario == s & tabel_ruin$Perusahaan == p, ]
      nilai <- ambil_psi(d_all)
      nilai <- nilai[!is.na(nilai) & nilai > 0]
      
      plot(NA, xlim = range(k_modal), ylim = range(nilai), log = "y",
           xlab = "k (modal awal = k x premi minggu pertama)",
           ylab = expression(psi(x, n)),
           main = paste0("PT Asuransi ", p, " ", nama_skenario[s]))
      
      for (r in c(0.15, 0.2)) {
        g <- gaya_rho[[as.character(r)]]
        for (j in seq_along(horizon_urut)) {
          dh <- d_all[d_all$rho == r & d_all$Horizon == horizon_urut[j], ]
          lines(dh$k, ambil_psi(dh), type = "b",
                lty = g$lty, pch = g$pch, col = warna[j])
        }
      }
    }
  }
  
  # Legenda bersama: horizon (warna) dan safety loading (jenis garis)
  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
  plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n", xlab = "", ylab = "")
  legend("bottom", horiz = TRUE, bty = "n", cex = 0.75, xpd = TRUE,
         legend = c(label_h, "Safety loading 15%", "Safety loading 20%"),
         col = c(warna, "black", "black"),
         lty = c(1, 1, 1, 1, 2), pch = c(NA, NA, NA, 19, 1))
  
  par(mfrow = c(1, 1), fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(5, 4, 4, 2))
}

plot_ruin("asimtotik")   # Gambar asimtotik
plot_ruin("MC")          # Gambar Monte Carlo