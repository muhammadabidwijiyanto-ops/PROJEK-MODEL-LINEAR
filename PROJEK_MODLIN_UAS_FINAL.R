# ==============================================================================
# PROYEK UAS MODEL LINEAR 2026
# Analisis Faktor-Faktor yang Mempengaruhi Kepuasan Pengguna
# Transportasi Listrik Kampus UIN Jakarta
# ==============================================================================

rm(list = ls())

# ------------------------------------------------------------------------------
# 1. LOAD PACKAGES & DEPENDENCIES
# ------------------------------------------------------------------------------
library(readxl)

required_packages <- c("car", "lmtest", "leaps", "caret")
for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    library(pkg, character.only = TRUE)
  }
}

# ------------------------------------------------------------------------------
# 2. LOAD & FILTER DATA
# ------------------------------------------------------------------------------
FILE_PATH <- "D:/Files/Downloads/Analisis Faktor-Faktor yang Mempengaruhi Kepuasan Pengguna terhadap Layanan Transportasi Listrik Kampus UIN Jakarta (Jawaban).xlsx"
df <- read_excel(FILE_PATH)

# Filter responden yang pernah menggunakan transportasi listrik
COL_FILTER <- "Apakah Anda pernah menggunakan layanan transportasi listrik di kampus UIN Jakarta?"
df <- df[tolower(df[[COL_FILTER]]) == "ya", ]



# ------------------------------------------------------------------------------
# 3. TRANSFORMASI & DEFINISI VARIABEL
# ------------------------------------------------------------------------------
# Variabel Respon (Y)
COL_Y <- "F. Kepuasaan Layanan\n\nSecara keseluruhan, saya puas terhadap layanan transportasi listrik di kampus UIN Jakarta."
df[[COL_Y]] <- as.numeric(df[[COL_Y]])
df$Kepuasan <- df[[COL_Y]]

# X1 = Kemudahan Akses
COLS_X1 <- c(
  "B. Kemudahan Akses\n\n1. Transportasi listrik mudah ditemukan di area kampus.",
  "2.  Lokasi pemberhentian atau tempat parkir transportasi listrik mudah dijangkau.",
  "3. Proses penggunaan transportasi listrik mudah dipahami."
)
df[COLS_X1] <- lapply(df[COLS_X1], as.numeric)
df$Kemudahan_Akses <- rowMeans(df[COLS_X1], na.rm = TRUE)

# X2 = Kenyamanan
COLS_X2 <- c(
  "C. Kenyamanan Layanan\n\n1. Transportasi listrik terasa nyaman saat digunakan.",
  "2. Kondisi kendaraan transportasi listrik terawat dengan baik.",
  "3. Perjalanan menggunakan transportasi listrik terasa menyenangkan."
)
df[COLS_X2] <- lapply(df[COLS_X2], as.numeric)
df$Kenyamanan <- rowMeans(df[COLS_X2], na.rm = TRUE)

# X3 = Kecepatan
COLS_X3 <- c(
  "D. Kecepatan Layanan\n\n1. Transportasi listrik membantu mempercepat mobilitas saya di dalam kampus.",
  "2. Waktu menunggu transportasi listrik relatif singkat.",
  "3. Transportasi listrik membantu menghemat waktu perjalanan di kampus."
)
df[COLS_X3] <- lapply(df[COLS_X3], as.numeric)
df$Kecepatan <- rowMeans(df[COLS_X3], na.rm = TRUE)

# X4 = Keamanan
COLS_X4 <- c(
  "E. Keamanan Penggunaan\n\n1. Saya merasa aman saat menggunakan transportasi listrik di kampus.",
  "2. Transportasi listrik memiliki fasilitas keamanan yang memadai.",
  "3. Risiko kecelakaan saat menggunakan transportasi listrik relatif kecil."
)
df[COLS_X4] <- lapply(df[COLS_X4], as.numeric)
df$Keamanan <- rowMeans(df[COLS_X4], na.rm = TRUE)

# Variabel Kategorik 1: Frekuensi Penggunaan
COL_FREK <- "A. Informasi Responden\n\n1. Frekuensi penggunaan transportasi listrik di kampus"
df$Frekuensi <- factor(
  trimws(df[[COL_FREK]]),
  levels = c(
    "Jarang (≤1 kali per minggu)",
    "Kadang-kadang (2–3 kali per minggu)",
    "Sering (≥4 kali per minggu)"
  )
)

# Variabel Kategorik 2: Kendaraan Pribadi
COL_KENDARAAN <- "2. Apakah Anda memiliki kendaraan pribadi?"
df$Kendaraan <- factor(trimws(df[[COL_KENDARAAN]]), levels = c("Tidak", "Ya"))

# Subset Data Analisis
vars_analysis <- c("Kepuasan", "Kemudahan_Akses", "Kenyamanan", "Kecepatan", "Keamanan", "Frekuensi", "Kendaraan")
analysis_data <- df[, vars_analysis]


# ------------------------------------------------------------------------------
# 4. EKSPLORASI DATA (DESKRIPTIF & DIAGNOSTIK AWAL)
# ------------------------------------------------------------------------------
str(analysis_data)
summary(analysis_data)
head(analysis_data)
nrow(analysis_data)

table(analysis_data$Frekuensi)
table(analysis_data$Kendaraan)

# Korelasi & Scatterplot Matrix untuk Variabel Kontinu
vars_contin <- c("Kemudahan_Akses", "Kenyamanan", "Kecepatan", "Keamanan", "Kepuasan")
cor(analysis_data[, vars_contin])
pairs(analysis_data[, vars_contin])

# ------------------------------------------------------------------------------
# 5. PEMODELAN REGRESI LINEAR
# ------------------------------------------------------------------------------
# Model Full
model_full <- lm(Kepuasan ~ Kemudahan_Akses + Kenyamanan + Kecepatan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
summary(model_full)

# Diagnostik Awal Model Full
shapiro.test(residuals(model_full))
qqnorm(residuals(model_full)); qqline(residuals(model_full))
bptest(model_full)
dwtest(model_full)
vif(model_full)

par(mfrow = c(2, 2))
plot(model_full)
residualPlots(model_full)
par(mfrow = c(1, 1))

# Model Backward Elimination
model_backward <- step(model_full, direction = "backward", trace = FALSE)
summary(model_backward)

# Best Subset Selection
best_subset <- regsubsets(Kepuasan ~ Kemudahan_Akses + Kenyamanan + Kecepatan + Keamanan + Frekuensi + Kendaraan, data = analysis_data, nvmax = 8)
summary(best_subset)

# --- Variasi Model Interaksi ---
model_I1 <- lm(Kepuasan ~ Kemudahan_Akses*Kenyamanan + Kecepatan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_I2 <- lm(Kepuasan ~ Kemudahan_Akses*Kecepatan + Kenyamanan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_I3 <- lm(Kepuasan ~ Kemudahan_Akses*Keamanan + Kenyamanan + Kecepatan + Frekuensi + Kendaraan, data = analysis_data)
model_I4 <- lm(Kepuasan ~ Kenyamanan*Kecepatan + Kemudahan_Akses + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_I5 <- lm(Kepuasan ~ Kenyamanan*Keamanan + Kemudahan_Akses + Kecepatan + Frekuensi + Kendaraan, data = analysis_data)
model_I6 <- lm(Kepuasan ~ Kecepatan*Keamanan + Kemudahan_Akses + Kenyamanan + Frekuensi + Kendaraan, data = analysis_data)

# --- Variasi Model Polinomial ---
model_P1 <- lm(Kepuasan ~ Kemudahan_Akses + I(Kemudahan_Akses^2) + Kenyamanan + Kecepatan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_P2 <- lm(Kepuasan ~ Kenyamanan + I(Kenyamanan^2) + Kemudahan_Akses + Kecepatan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_P3 <- lm(Kepuasan ~ Kecepatan + I(Kecepatan^2) + Kemudahan_Akses + Kenyamanan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_P4 <- lm(Kepuasan ~ Keamanan + I(Keamanan^2) + Kemudahan_Akses + Kenyamanan + Kecepatan + Frekuensi + Kendaraan, data = analysis_data)

# --- Variasi Model Interaksi + Polinomial ---
model_IP1 <- lm(Kepuasan ~ Kemudahan_Akses*Kenyamanan + I(Kemudahan_Akses^2) + Kecepatan + Keamanan + Frekuensi + Kendaraan, data = analysis_data)
model_IP2 <- lm(Kepuasan ~ Kenyamanan*Kenyamanan + I(Kenyamanan^2) + Kemudahan_Akses + Kecepatan + Frekuensi + Kendaraan, data = analysis_data)
model_IP3 <- lm(Kepuasan ~ Kecepatan*Keamanan + I(Kecepatan^2) + Kemudahan_Akses + Kenyamanan + Frekuensi + Kendaraan, data = analysis_data)

# --- Variasi Model 'b' (Tanpa Frekuensi Penggunaan) ---
model_I1b  <- lm(Kepuasan ~ Kemudahan_Akses*Kenyamanan + Kecepatan + Keamanan + Kendaraan, data = analysis_data)
model_I2b  <- lm(Kepuasan ~ Kemudahan_Akses*Kecepatan + Kenyamanan + Keamanan + Kendaraan, data = analysis_data)
model_I3b  <- lm(Kepuasan ~ Kemudahan_Akses*Keamanan + Kenyamanan + Kecepatan + Kendaraan, data = analysis_data)
model_I4b  <- lm(Kepuasan ~ Kenyamanan*Kecepatan + Kemudahan_Akses + Keamanan + Kendaraan, data = analysis_data)
model_I5b  <- lm(Kepuasan ~ Kenyamanan*Keamanan + Kemudahan_Akses + Kecepatan + Kendaraan, data = analysis_data)
model_I6b  <- lm(Kepuasan ~ Kecepatan*Keamanan + Kemudahan_Akses + Kenyamanan + Kendaraan, data = analysis_data)

model_P1b  <- lm(Kepuasan ~ Kemudahan_Akses + I(Kemudahan_Akses^2) + Kenyamanan + Kecepatan + Keamanan + Kendaraan, data = analysis_data)
model_P2b  <- lm(Kepuasan ~ Kenyamanan + I(Kenyamanan^2) + Kemudahan_Akses + Kecepatan + Keamanan + Kendaraan, data = analysis_data)
model_P3b  <- lm(Kepuasan ~ Kecepatan + I(Kecepatan^2) + Kemudahan_Akses + Kenyamanan + Keamanan + Kendaraan, data = analysis_data)
model_P4b  <- lm(Kepuasan ~ Keamanan + I(Keamanan^2) + Kemudahan_Akses + Kenyamanan + Kecepatan + Kendaraan, data = analysis_data)

model_IP1b <- lm(Kepuasan ~ Kemudahan_Akses*Kenyamanan + I(Kemudahan_Akses^2) + Kecepatan + Keamanan + Kendaraan, data = analysis_data)
model_IP2b <- lm(Kepuasan ~ Kenyamanan*Keamanan + I(Kenyamanan^2) + Kemudahan_Akses + Kecepatan + Kendaraan, data = analysis_data)
model_IP3b <- lm(Kepuasan ~ Kecepatan*Keamanan + I(Kecepatan^2) + Kemudahan_Akses + Kenyamanan + Kendaraan, data = analysis_data)
model_IP4b <- lm(Kepuasan ~ Kemudahan_Akses + I(Kemudahan_Akses^2) + Kenyamanan + Kecepatan + Keamanan + Kendaraan + Kemudahan_Akses:Kecepatan, data = analysis_data)

# ------------------------------------------------------------------------------
# 6. EVALUASI DAN PERBANDINGAN MODEL
# ------------------------------------------------------------------------------
# Fungsi Helper RMSE
rmse <- function(model) {
  sqrt(mean(residuals(model)^2))
}

# List Semua Model untuk Komparasi
model_list <- list(
  Full = model_full, Backward = model_backward,
  I1 = model_I1, I2 = model_I2, I3 = model_I3, I4 = model_I4, I5 = model_I5, I6 = model_I6,
  P1 = model_P1, P2 = model_P2, P3 = model_P3, P4 = model_P4,
  IP1 = model_IP1, IP2 = model_IP2, IP3 = model_IP3,
  I1b = model_I1b, I2b = model_I2b, I3b = model_I3b, I4b = model_I4b, I5b = model_I5b, I6b = model_I6b,
  P1b = model_P1b, P2b = model_P2b, P3b = model_P3b, P4b = model_P4b,
  IP1b = model_IP1b, IP2b = model_IP2b, IP3b = model_IP3b, IP4b = model_IP4b
)

# Pembuatan Tabel Perbandingan
hasil_model <- data.frame(
  Model  = names(model_list),
  R2     = sapply(model_list, function(x) summary(x)$r.squared),
  Adj_R2 = sapply(model_list, function(x) summary(x)$adj.r.squared),
  AIC    = sapply(model_list, AIC),
  BIC    = sapply(model_list, BIC),
  RMSE   = sapply(model_list, rmse)
)

# Pengurutan Berdasarkan Kriteria Evaluasi
hasil_adjR2 <- hasil_model[order(-hasil_model$Adj_R2), ]
hasil_AIC   <- hasil_model[order(hasil_model$AIC), ]
hasil_BIC   <- hasil_model[order(hasil_model$BIC), ]
hasil_RMSE  <- hasil_model[order(hasil_model$RMSE), ]

# Tampilkan salah satu hasil urutan (Contoh: Berdasarkan AIC)
print(hasil_AIC)

# ------------------------------------------------------------------------------
# 7. VALIDASI SILANG (CROSS VALIDATION)
# ------------------------------------------------------------------------------
set.seed(123)

ctrl <- trainControl(
  method = "cv",
  number = 10
)

# CV Model IP4b
cv_IP4b <- train(
  Kepuasan ~
    Kemudahan_Akses +
    I(Kemudahan_Akses^2) +
    Kenyamanan +
    Kecepatan +
    Keamanan +
    Kendaraan +
    Kemudahan_Akses:Kecepatan,
  data = analysis_data,
  method = "lm",
  trControl = ctrl
)

# CV Model Backward
cv_backward <- train(
  Kepuasan ~
    Kemudahan_Akses +
    Kenyamanan +
    Kecepatan +
    Keamanan +
    Kendaraan,
  data = analysis_data,
  method = "lm",
  trControl = ctrl
)

# Tabel Hasil Cross Validation
hasil_cv <- data.frame(
  Model = c("IP4b", "Backward"),
  RMSE = c(
    cv_IP4b$results$RMSE,
    cv_backward$results$RMSE
  ),
  Rsquared = c(
    cv_IP4b$results$Rsquared,
    cv_backward$results$Rsquared
  ),
  MAE = c(
    cv_IP4b$results$MAE,
    cv_backward$results$MAE
  )
)

print(hasil_cv)
summary(model_IP4b)
# ------------------------------------------------------------------------------
# 8. UJI ASUMSI FINAL (MODEL BACKWARD DAN IP4b)
# ------------------------------------------------------------------------------

uji_asumsi_final <- function(model, nama_model){
  
  cat("\n========================================\n")
  cat("MODEL", nama_model, "\n")
  cat("========================================\n\n")
  
  cat("----- SUMMARY -----\n")
  print(summary(model))
  
  cat("\n----- VIF -----\n")
  
  if(nama_model == "IP4b"){
    print(vif(model, type = "predictor"))
  } else{
    print(vif(model))
  }
  
  cat("\n----- SHAPIRO-WILK -----\n")
  print(shapiro.test(residuals(model)))
  
  cat("\n----- BREUSCH-PAGAN -----\n")
  print(bptest(model))
  
  cat("\n----- DURBIN-WATSON -----\n")
  print(dwtest(model))
  
  cat("\n----- PLOT DIAGNOSTIK -----\n")
  
  par(mfrow = c(2,2))
  plot(model)
  par(mfrow = c(1,1))
}

# ------------------------------------------------------------------------------
# MENJALANKAN UJI ASUMSI
# ------------------------------------------------------------------------------

uji_asumsi_final(model_backward, "Backward")
uji_asumsi_final(model_IP4b, "IP4b")
