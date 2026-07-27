# LOAD PACKAGE

library(readr)
library(dplyr)
library(ggplot2)
library(survival)
library(survminer)

# BACA DATA

KankerData <- read_delim(
  "Downloads/KankerData.csv",
  delim = ";",
  escape_double = FALSE,
  trim_ws = TRUE
)

# SELECT & RENAME VARIABEL

Data_Kanker <- KankerData %>%
  select(
    Gender, AgeGroup, smokinghabit,
    backgroundind, comorind, comorbidity,
    deceasedind, decdate, diagnosisdate,
    inistage, histology
  ) %>%
  rename(
    Jenis_Kelamin = Gender,
    Kelompok_Usia = AgeGroup,
    Kebiasaan_Merokok = smokinghabit,
    Riwayat_Kanker_Keluarga = backgroundind,
    Ada_Komorbiditas = comorind,
    Jenis_Komorbiditas = comorbidity,
    Meninggal = deceasedind,
    Tanggal_Kematian = decdate,
    Tanggal_Diagnosis = diagnosisdate,
    Stadium_Awal = inistage,
    Hasil_Histologi = histology
  )

# RECODE VARIABEL

Data_Kanker <- Data_Kanker %>%
  mutate(
    Jenis_Kelamin = ifelse(Jenis_Kelamin == "Male", 1, 0),
    Ada_Komorbiditas = ifelse(Ada_Komorbiditas == "Yes", 1, 0),
    Meninggal = ifelse(Meninggal == "Yes", 1, 0)
  )

Data_Kanker$Kelompok_Usia <- recode(
  Data_Kanker$Kelompok_Usia,
  "[30 - 49]" = 1,
  "[49 - 64]" = 2,
  "[64 - 90]" = 3
)

Data_Kanker <- Data_Kanker %>%
  mutate(
    Kebiasaan_Merokok = factor(
      Kebiasaan_Merokok,
      levels = c(
        "No Smoker (<100 cigarettes/life time)",
        "Former Smoker (> 1 year)",
        "Active Smoker"
      )
    ),
    Stadium_Awal = factor(
      Stadium_Awal,
      levels = c("IA", "IB", "IIIA", "IIIB", "IIIC", "IVA", "IVB")
    )
  )

# KONVERSI FORMAT TANGGAL

Data_Kanker <- Data_Kanker %>%
  mutate(
    Tanggal_Diagnosis = as.Date(Tanggal_Diagnosis, format = "%d/%m/%Y"),
    Tanggal_Kematian  = as.Date(Tanggal_Kematian,  format = "%d/%m/%Y")
  )

# FILTER DATA

Data_Kanker <- Data_Kanker %>%
  filter(
    Hasil_Histologi %in% c(
      "Adenocarcinoma",
      "Squamous",
      "Large cell carcinoma"
    ),
    Tanggal_Diagnosis >= as.Date("2016-01-01"),
    Tanggal_Diagnosis <= as.Date("2020-12-31"),
    Stadium_Awal %in% c("IIIA", "IIIB", "IIIC", "IVA", "IVB")
  )

Data_Kanker <- Data_Kanker %>%
  mutate(
    Stadium_Kanker_Label = case_when(
      Stadium_Awal %in% c("IIIA", "IIIB", "IIIC") ~ "III",
      Stadium_Awal %in% c("IVA", "IVB") ~ "IV"
    ),
    Stadium_Kanker_Label = factor(
      Stadium_Kanker_Label,
      levels = c("III", "IV")
    )
  )

# STATUS EVENT & WAKTU SURVIVAL

tanggal_akhir <- as.Date("2020-12-31")

Data_Kanker <- Data_Kanker %>%
  mutate(
    Status_Event = ifelse(
      Meninggal == 1 &
        !is.na(Tanggal_Kematian) &
        Tanggal_Kematian <= tanggal_akhir,
      1, 0
    ),
    Waktu_Survival_Hari = ifelse(
      Status_Event == 1,
      as.numeric(Tanggal_Kematian - Tanggal_Diagnosis),
      as.numeric(tanggal_akhir - Tanggal_Diagnosis)
    )
  )

# barplot
# 1. Kelompok Usia
ggplot(Data_Kanker, aes(x = factor(Kelompok_Usia))) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.3,
    size = 4
  ) +
  scale_x_discrete(
    labels = c(
      "1" = "30–49",
      "2" = "49–64",
      "3" = "64–90"
    )
  ) +
  labs(
    x = "Kelompok Usia (tahun)",
    y = "Jumlah Pasien",
    title = "Distribusi Pasien Berdasarkan Kelompok Usia"
  ) +
  theme_minimal()

# 2. Jenis Kelamin
ggplot(Data_Kanker, aes(x = factor(Jenis_Kelamin))) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.3,
    size = 4
  ) +
  scale_x_discrete(
    labels = c(
      "0" = "Perempuan",
      "1" = "Laki-laki"
    )
  ) +
  labs(
    x = "Jenis Kelamin",
    y = "Jumlah Pasien",
    title = "Distribusi Pasien Berdasarkan Jenis Kelamin"
  ) +
  theme_minimal()

# 3. Status Merokok
ggplot(Data_Kanker, aes(x = Kebiasaan_Merokok)) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.3,
    size = 4
  ) +
  scale_x_discrete(
    labels = c(
      "No Smoker (<100 cigarettes/life time)" = "Non Perokok",
      "Former Smoker (> 1 year)"              = "Mantan Perokok",
      "Active Smoker"                         = "Perokok Aktif"
    )
  ) +
  labs(
    x = "Status Merokok",
    y = "Jumlah Pasien",
    title = "Distribusi Pasien Berdasarkan Status Merokok"
  ) +
  theme_minimal()

# 4. Stadium Kanker
ggplot(Data_Kanker, aes(x = Stadium_Kanker_Label)) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.3,
    size = 4
  ) +
  labs(
    x = "Stadium Kanker",
    y = "Jumlah Pasien",
    title = "Distribusi Pasien Berdasarkan Stadium Kanker"
  ) +
  theme_minimal()

# 5. Histologi
ggplot(Data_Kanker, aes(x = Hasil_Histologi)) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.3,
    size = 4
  ) +
  scale_x_discrete(
    labels = c(
      "Adenocarcinoma"       = "Adenokarsinoma",
      "Squamous"             = "Karsinoma Sel Skuamosa",
      "Large cell carcinoma" = "Karsinoma Sel Besar"
    )
  ) +
  labs(
    x = "Tipe Histologi",
    y = "Jumlah Pasien",
    title = "Distribusi Pasien Berdasarkan Tipe Histologi"
  ) +
  theme_minimal()

# 6. Komorbiditas
ggplot(Data_Kanker, aes(x = factor(Ada_Komorbiditas))) +
  geom_bar(fill = "steelblue") +
  geom_text(
    stat = "count",
    aes(label = after_stat(count)),
    vjust = -0.3,
    size = 4
  ) +
  scale_x_discrete(
    labels = c(
      "0" = "Tidak Ada Komorbiditas",
      "1" = "Ada Komorbiditas"
    )
  ) +
  labs(
    x = "Status Komorbiditas",
    y = "Jumlah Pasien",
    title = "Distribusi Pasien Berdasarkan Status Komorbiditas"
  ) +
  theme_minimal()
# 4.2
# OBJEK SURVIVAL

surv_object <- Surv(
  time  = Data_Kanker$Waktu_Survival_Hari,
  event = Data_Kanker$Status_Event
)

# KURVA KAPLAN–MEIER 

km_all <- survfit(surv_object ~ 1, data = Data_Kanker)

ggsurvplot(
  km_all,
  data = Data_Kanker,
  risk.table = TRUE,
  risk.table.fontsize = 6.5,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Pasien NSCLC",
  ggtheme = theme_classic() +
    theme(
      text = element_text(size = 18),
      plot.title = element_text(size = 20, face = "bold"),
      axis.title = element_text(size = 18),
      axis.text = element_text(size = 16)
    )
)

# Kaplan Meier & Log-Rank

km_usia <- survfit(
  surv_object ~ factor(Kelompok_Usia),
  data = Data_Kanker
)

ggsurvplot(
  km_usia,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  pval = TRUE,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Berdasarkan Kelompok Usia",
  legend.title = "Kelompok Usia",
  legend.labs = c("30–49 tahun", "49–64 tahun", "64–90 tahun"),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),   # <- memperbesar angka hari
      axis.text.y = element_text(size = 14)
    )
)

logrank_usia <- survdiff(
  surv_object ~ factor(Kelompok_Usia),
  data = Data_Kanker
)

logrank_usia

# KM berdasarkan jenis kelamin
km_gender <- survfit(
  surv_object ~ factor(Jenis_Kelamin),
  data = Data_Kanker
)

ggsurvplot(
  km_usia,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  pval = TRUE,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Berdasarkan Kelompok Usia",
  legend.title = "Kelompok Usia",
  legend.labs = c("30–49 tahun", "49–64 tahun", "64–90 tahun"),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16)
    )
)

logrank_usia <- survdiff(
  surv_object ~ factor(Kelompok_Usia),
  data = Data_Kanker
)

logrank_usia

# KM berdasarkan jenis kelamin
km_gender <- survfit(
  surv_object ~ factor(Jenis_Kelamin),
  data = Data_Kanker
)

ggsurvplot(
  km_gender,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Pasien NSCLC Berdasarkan Jenis Kelamin",
  legend.title = "Jenis Kelamin",
  legend.labs = c("Perempuan", "Laki-laki"),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16)
    )
)

logrank_gender <- survdiff(
  surv_object ~ factor(Jenis_Kelamin),
  data = Data_Kanker
)

logrank_gender

# KM berdasarkan status merokok
km_merokok <- survfit(
  surv_object ~ Kebiasaan_Merokok,
  data = Data_Kanker
)

ggsurvplot(
  km_merokok,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Pasien NSCLC Berdasarkan Status Merokok",
  legend.title = "Status Merokok",
  legend.labs = c("Non Perokok", "Mantan Perokok", "Perokok Aktif"),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16)
    )
)

logrank_merokok <- survdiff(
  surv_object ~ Kebiasaan_Merokok,
  data = Data_Kanker
)

logrank_merokok

# Kaplan–Meier Stadium
km_stadium <- survfit(
  surv_object ~ Stadium_Kanker_Label,
  data = Data_Kanker
)

ggsurvplot(
  km_stadium,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Berdasarkan Stadium Kanker",
  legend.title = "Stadium Kanker",
  legend.labs = c("Stadium III", "Stadium IV"),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16)
    )
)

# Log-rank Stadium
logrank_stadium <- survdiff(
  surv_object ~ Stadium_Kanker_Label,
  data = Data_Kanker
)

logrank_stadium

# Kaplan–Meier Histologi
km_histologi <- survfit(
  surv_object ~ Hasil_Histologi,
  data = Data_Kanker
)

ggsurvplot(
  km_histologi,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Berdasarkan Tipe Histologi",
  legend.title = "Tipe Histologi",
  legend.labs = c(
    "Adenokarsinoma",
    "Karsinoma Sel Skuamosa",
    "Karsinoma Sel Besar"
  ),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16)
    )
)

# Log-rank Histologi
logrank_histologi <- survdiff(
  surv_object ~ Hasil_Histologi,
  data = Data_Kanker
)

logrank_histologi

# Kaplan–Meier Komorbiditas
km_komorbid <- survfit(
  surv_object ~ factor(Ada_Komorbiditas),
  data = Data_Kanker
)

ggsurvplot(
  km_komorbid,
  data = Data_Kanker,
  conf.int = FALSE,
  censor.shape = "+",
  censor.size = 3,
  risk.table = TRUE,
  risk.table.height = 0.25,
  risk.table.fontsize = 6,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Bertahan Hidup",
  title = "Kurva Kaplan–Meier Berdasarkan Status Komorbiditas",
  legend.title = "Komorbiditas",
  legend.labs = c("Tidak Ada", "Ada"),
  ggtheme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.7),
      axis.text = element_text(size = 16),
      axis.title = element_text(size = 18),
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold")
    ),
  tables.theme = theme_classic() +
    theme(
      axis.line = element_line(size = 0.6),
      axis.title = element_blank(),
      axis.text.x = element_text(size = 16),
      axis.text.y = element_text(size = 16)
    )
)

# Log-rank Komorbiditas
logrank_komorbid <- survdiff(
  surv_object ~ factor(Ada_Komorbiditas),
  data = Data_Kanker
)

logrank_komorbid

cox_model <- coxph(
  surv_object ~ factor(Kelompok_Usia) +
    factor(Jenis_Kelamin) +
    Kebiasaan_Merokok +
    Stadium_Kanker_Label +
    Hasil_Histologi +
    factor(Ada_Komorbiditas),
  data = Data_Kanker
)


# Uji Asumsi Proportional Hazard
ph_test <- cox.zph(cox_model)
ph_test

# Plot residual Schoenfeld
ggcoxzph(ph_test)
cox_model <- coxph(
  Surv(Waktu_Survival_Hari, Status_Event) ~
    factor(Kelompok_Usia) +
    factor(Jenis_Kelamin) +
    Kebiasaan_Merokok +
    Stadium_Kanker_Label +
    Hasil_Histologi +
    factor(Ada_Komorbiditas),
  data = Data_Kanker
)

summary(cox_model)

cox_model2 <- coxph(
  Surv(Waktu_Survival_Hari, Status_Event) ~
    Stadium_Kanker_Label +
    Hasil_Histologi,
  data = Data_Kanker
)

summary(cox_model2)

library(coxphf)
cox_firth <- coxphf(
  Surv(Waktu_Survival_Hari, Status_Event) ~
    factor(Kelompok_Usia) +
    factor(Jenis_Kelamin) +
    Kebiasaan_Merokok +
    Stadium_Kanker_Label +
    Hasil_Histologi +
    factor(Ada_Komorbiditas),
  data = Data_Kanker,
  pl = TRUE,
  maxit = 1000,
  maxstep = 0.1
)

summary(cox_firth)

cox_firth2 <- coxphf(
  Surv(Waktu_Survival_Hari, Status_Event) ~
    Stadium_Kanker_Label +
    Hasil_Histologi,
  data = Data_Kanker,
  pl = TRUE,
  maxit = 1000,
  maxstep = 0.1
)

summary(cox_firth2)

AIC(cox_firth2)
AIC(cox_model2)

# Calibration Slope
lp <- predict(cox_model2, type = "lp")

cal_model <- coxph(
  Surv(Waktu_Survival_Hari, Status_Event) ~ lp,
  data = Data_Kanker
)

summary(cal_model)

lp_firth <- predict(cox_firth2)

cal_firth <- coxph(
  Surv(Waktu_Survival_Hari, Status_Event) ~ lp_firth,
  data = Data_Kanker
)

summary(cal_firth)

# C-index
summary(cox_model2)
summary(cal_firth)

km_obs <- survfit(
  Surv(Waktu_Survival_Hari, Status_Event) ~ 1,
  data = Data_Kanker
)

pred_all <- survfit(
  cox_model2,
  newdata = Data_Kanker
)

pred_mean <- rowMeans(pred_all$surv)

plot(
  km_obs,
  conf.int = FALSE,
  col = "black",
  lwd = 2,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Survival",
  main = "Observed vs Predicted Survival Curve"
)

lines(
  pred_all$time,
  pred_mean,
  col = "red",
  lwd = 2,
  lty = 2
)

legend(
  "topright",
  legend = c(
    "Observed (Kaplan-Meier)",
    "Predicted (Model)"
  ),
  col = c("black", "red"),
  lwd = 2,
  lty = c(1,2)
)

lp_firth <- predict(cox_firth2)

Data_Kanker$risk_group <- ifelse(
  lp_firth > median(lp_firth),
  "Risiko Tinggi",
  "Risiko Rendah"
)

km_firth <- survfit(
  Surv(Waktu_Survival_Hari, Status_Event) ~ risk_group,
  data = Data_Kanker
)

ggsurvplot(
  km_firth,
  data = Data_Kanker,
  risk.table = TRUE,
  conf.int = FALSE,
  pval = TRUE,
  xlab = "Waktu Survival (hari)",
  ylab = "Probabilitas Survival",
  title = "Kurva Survival Berdasarkan Risk Score Model Firth",
  legend.title = "Kelompok Risiko",
  legend.labs = c("Risiko Rendah", "Risiko Tinggi"),
  ggtheme = theme_classic()
)

# Cek Iterasi
cox_model2$iter
cox_firth$iter

