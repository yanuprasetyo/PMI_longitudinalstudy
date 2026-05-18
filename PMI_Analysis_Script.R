# ============================================================
#
#  SCRIPT ANALISIS DATA PANEL PMI 2022-2024
#  Reproduksi lengkap analisis dan visualisasi dalam paper:
#
#  "Beyond Remittances: Microenterprise Sustainability Among
#   Returnee Migrant Workers in Indonesia"
#
# ------------------------------------------------------------
#  OUTPUT YANG DIHASILKAN
#  - Tabel 1   : Statistik deskriptif panel (di konsol)
#  - Figure 1  : Alluvial plot trajektori kondisi usaha
#  - Figure 2  : Kondisi usaha per kabupaten (2024)
#  - Figure 6  : Forest plot regresi logistik ordinal (OLR)
#  - Seluruh uji statistik yang dilaporkan dalam paper
#
# ------------------------------------------------------------
#  CARA PAKAI
#  1. Letakkan file 180_PE.xlsx di working directory Anda
#     (cek dengan getwd(), ubah dengan setwd("path/anda"))
#  2. Jalankan seluruh script: Ctrl+A lalu Ctrl+Enter
#  3. Gambar PNG tersimpan otomatis di working directory
#
# ------------------------------------------------------------
#  VERSI R: >= 4.1.0
# ============================================================


# ============================================================
# BAGIAN 1  INSTALASI DAN PEMUATAN PACKAGE
# ============================================================
# Instal semua package yang belum ada, lalu muat semuanya.
# Jika sudah pernah instal, blok install.packages() bisa skip.

pkg_needed <- c(
  "readxl",    # baca file .xlsx
  "dplyr",     # manipulasi data (filter, mutate, summarise)
  "tidyr",     # pivot_longer / pivot_wider
  "ggplot2",   # visualisasi
  "ggalluvial",# alluvial / Sankey plot (Figure 1)
  "scales",    # format label sumbu (percent_format, dll)
  "forcats",   # reorder faktor
  "MASS"       # fungsi polr() untuk ordinal logistic regression
)

to_install <- pkg_needed[!pkg_needed %in% installed.packages()[, "Package"]]
if (length(to_install) > 0) {
  message("Menginstal package: ", paste(to_install, collapse = ", "))
  install.packages(to_install, dependencies = TRUE)
}

# Muat package
suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(ggalluvial)
  library(scales)
  library(forcats)
  library(MASS)
})

# Catatan penting:
# MASS::select() menimpa dplyr::select().
# Di seluruh script ini ditulis dplyr::select() secara eksplisit.
message("Semua package berhasil dimuat.")


# ============================================================
# BAGIAN 2  MUAT DATA
# ============================================================
# File 180_PE.xlsx berisi 180 baris (usaha yang aktif sepanjang
# 2022-2024) dan 109 kolom (variabel).
# Pastikan nama file dan lokasi sudah benar.

df_raw <- read_excel(
  path   = "180_PE.xlsx",
  sheet  = "Sheet1",
  na     = c("", "NA")
)

message(sprintf("Data dimuat: %d baris, %d kolom.", nrow(df_raw), ncol(df_raw)))
# Ekspektasi: 180 baris, 109 kolom


# ============================================================
# BAGIAN 3  FUNGSI-FUNGSI RECODE
# ============================================================

# ── 3a. Recode kondisi usaha ──────────────────────────────────
# Aturan:
#   - Jika ada kata "meningkat" di mana saja → Improving
#     (termasuk respons multi-pilih seperti "Omset menurun
#      Produksi meningkat" → dikodekan Improving karena ada
#      elemen positif; sesuai metode dalam paper)
#   - Jika ada "menurun" TAPI tidak ada "meningkat" → Declining
#   - Jika "Biasa saja" → Stable
#   - Selain itu (termasuk respons di luar ketiga kategori) → NA

recode_cond <- function(x) {
  dplyr::case_when(
    grepl("meningkat", x, ignore.case = TRUE) ~ "Improving",
    grepl("menurun",   x, ignore.case = TRUE) ~ "Declining",
    grepl("Biasa",     x, ignore.case = TRUE) ~ "Stable",
    TRUE                                       ~ NA_character_
  )
}

# ── 3b. Recode bracket profit/omzet ke titik tengah ──────────
# Bracket IDR dikonversi ke nilai titik tengah (satuan: juta IDR).
# Digunakan untuk uji non-parametrik (Wilcoxon, Kruskal-Wallis).
#
#   0–1 juta      → 0.5
#   1–2 juta      → 1.5
#   2–3 juta      → 2.5
#   3–4 juta      → 3.5
#   4–5 juta      → 4.5
#   > 5 juta      → 6.0  (titik tengah konservatif)

recode_bracket <- function(x) {
  dplyr::case_when(
    x == "0 - 1.000.000"                ~ 0.5,
    x == "1.000.000-2.000.000"          ~ 1.5,
    x == "2.000.000-3.000.000"          ~ 2.5,
    x == "3.000.000-4.000.000"          ~ 3.5,
    x == "4.000.000-5.000.000"          ~ 4.5,
    grepl("Di atas 5", x, fixed = TRUE) ~ 6.0,
    TRUE                                ~ NA_real_
  )
}

# ── 3c. Recode sumber modal (untuk variabel savings) ─────────
# Mengikuti logika yang sama dengan paper:
#   NA pada Modal22 → dikodekan "Other" (bukan NA),
#   sehingga savings = 0 untuk yang tidak menjawab.
# Ini memastikan seluruh 180 obs masuk dalam model OLR.

recode_modal <- function(x) {
  dplyr::case_when(
    grepl("tabungan", x, ignore.case = TRUE) &
      !grepl("Pinjaman|Bantuan|kredit", x, ignore.case = TRUE) ~ "Personal savings",
    grepl("Pinjaman|kredit|Perbankan", x, ignore.case = TRUE)  ~ "Loan/credit",
    grepl("Bantuan", x, ignore.case = TRUE)                    ~ "Government grant",
    grepl("tabungan", x, ignore.case = TRUE) &
      grepl("Pinjaman|kredit", x, ignore.case = TRUE)          ~ "Mixed",
    TRUE                                                        ~ "Other"
  )
}

# ── 3d. Recode saluran pemasaran ─────────────────────────────
recode_mkt <- function(x) {
  dplyr::case_when(
    grepl("Dua-duanya", x, fixed = TRUE) ~ "Hybrid",
    grepl("Online|Daring", x)            ~ "Online-only",
    grepl("Offline|Luring", x)           ~ "Offline-only",
    TRUE                                 ~ NA_character_
  )
}


# ============================================================
# BAGIAN 4  BUAT DATAFRAME ANALITIK
# ============================================================

df <- df_raw %>%
  mutate(

    # ── Demografi ─────────────────────────────────────────
    gender      = ifelse(Gender == "Perempuan", "Female", "Male"),
    female      = as.integer(Gender == "Perempuan"),
    age_2022    = as.numeric(Umur22),
    # Usia distandarisasi (mean=0, SD=1) untuk regresi
    age_c       = as.numeric(scale(as.numeric(Umur22))),
    married     = as.integer(Kawin22 == "Kawin"),
    district    = Kabupaten,

    # ── Kondisi usaha (variabel dependen utama) ───────────
    cond22      = recode_cond(Kondisiusaha22),
    cond23      = recode_cond(Kondisiusaha23),
    cond24      = recode_cond(Kondisiusaha24),

    # Ordered factor (dibutuhkan oleh polr())
    cond22_ord  = factor(cond22,
                          levels  = c("Declining", "Stable", "Improving"),
                          ordered = TRUE),
    cond24_ord  = factor(cond24,
                          levels  = c("Declining", "Stable", "Improving"),
                          ordered = TRUE),

    # ── Profit dan omzet (juta IDR, titik tengah) ─────────
    profit22    = recode_bracket(Profit22),
    profit23    = recode_bracket(Profit23),
    profit24    = recode_bracket(Profit24),
    omzet22     = recode_bracket(Omzet22),
    omzet23     = recode_bracket(Omzet23),
    omzet24     = recode_bracket(Omzet24),

    # ── Pemasaran ─────────────────────────────────────────
    mkt22       = recode_mkt(Pemasaran22),
    mkt23       = recode_mkt(Pemasaran23),
    mkt24       = recode_mkt(Pemasaran24),

    # ── Modal (sumber kapital awal) ───────────────────────
    # NA → "Other" → savings = 0 (lihat catatan pada recode_modal)
    modal22_cat = recode_modal(Modal22),
    savings     = as.integer(modal22_cat == "Personal savings"),

    # ── Formalisasi ────────────────────────────────────────
    licensed22  = as.integer(Ijin22 == "Ya"),
    licensed23  = as.integer(Ijin23 == "Ya"),
    licensed24  = as.integer(Ijin24 == "Ya"),
    # NA → 0 (tidak berizin/tidak tahu = diperlakukan tidak berizin)
    licensed24_f = as.integer(!is.na(Ijin24) & Ijin24 == "Ya"),
    certified22 = as.integer(Sertifikasi22 == "Ya"),
    certified24 = as.integer(Sertifikasi24 == "Ya"),

    # ── Akses kredit ───────────────────────────────────────
    credit22    = as.integer(Kredit22 == "Ya"),
    credit23    = as.integer(Kredit23 == "Ya"),
    credit24    = as.integer(Kredit24 == "Ya"),
    # NA → 0 untuk model OLR
    credit24_f  = as.integer(!is.na(Kredit24) & Kredit24 == "Ya"),

    # ── Lingkup pasar ──────────────────────────────────────
    # Mengikuti paper: setiap respons yang mengandung kata "Lokal"
    # dikodekan sebagai "Local" (= 1), termasuk kombinasi seperti
    # "Lokal ... Kabupaten". Respons non-Lokal = 0.
    # Ini berbeda dengan pendekatan ketat (hanya-lokal);
    # pendekatan ini menghasilkan OR dan p-value yang dilaporkan paper.
    scope24     = ifelse(
      grepl("Lokal", Lingkup24, ignore.case = TRUE),
      "Local", "Wider"
    ),
    local_mkt   = ifelse(
      is.na(Lingkup24), 0L,
      as.integer(grepl("Lokal", Lingkup24, ignore.case = TRUE))
    ),

    # Versi tahun 2022 (untuk eksplorasi)
    scope22     = ifelse(
      grepl("Lokal", Lingkup22, ignore.case = TRUE),
      "Local", "Wider"
    ),
    local22     = as.integer(grepl("Lokal", Lingkup22, ignore.case = TRUE))
  )

message(sprintf(
  "Dataframe analitik: %d baris, %d kolom.",
  nrow(df), ncol(df)
))


# ============================================================
# BAGIAN 5  TABEL 1: STATISTIK DESKRIPTIF PANEL
# ============================================================

GARIS <- paste(rep("=", 65), collapse = "")
cat("\n")
cat(GARIS, "\n")
cat("TABEL 1. STATISTIK DESKRIPTIF PANEL (N = 180)\n")
cat(GARIS, "\n")

# ── A. Profil Sampel ──────────────────────────────────────────
cat("\nA. PROFIL SAMPEL\n")
cat(sprintf("   N usaha aktif (panel konsisten)        : %d\n", nrow(df)))
cat(sprintf("   Perempuan (%%)                          : %.1f%%\n",
            mean(df$female) * 100))
cat(sprintf("   Rerata usia 2022, tahun (SD)           : %.1f (%.1f)\n",
            mean(df$age_2022, na.rm = TRUE), sd(df$age_2022, na.rm = TRUE)))
cat(sprintf("   Menikah (%%)                            : %.1f%%\n",
            mean(df$married, na.rm = TRUE) * 100))

# ── B. Kondisi Usaha ──────────────────────────────────────────
cat("\nB. KONDISI USAHA\n")
for (yr in list(list("22", "2022"), list("23", "2023"), list("24", "2024"))) {
  v     <- df[[paste0("cond", yr[[1]])]]
  n_v   <- sum(!is.na(v))
  n_imp <- sum(v == "Improving", na.rm = TRUE)
  n_sta <- sum(v == "Stable",    na.rm = TRUE)
  n_dec <- sum(v == "Declining", na.rm = TRUE)
  cat(sprintf("   %s (n=%d valid)\n", yr[[2]], n_v))
  cat(sprintf("     Improving  : %d (%.1f%%)\n", n_imp, n_imp / n_v * 100))
  cat(sprintf("     Stable     : %d (%.1f%%)\n", n_sta, n_sta / n_v * 100))
  cat(sprintf("     Declining  : %d (%.1f%%)\n", n_dec, n_dec / n_v * 100))
}

# ── C. Kinerja Keuangan ───────────────────────────────────────
cat("\nC. KINERJA KEUANGAN — PROFIT BERSIH BULANAN\n")
cat(sprintf("   Median profit 2022                     : IDR %.1f juta\n",
            median(df$profit22, na.rm = TRUE)))
cat(sprintf("   Median profit 2024                     : IDR %.1f juta\n",
            median(df$profit24, na.rm = TRUE)))
cat(sprintf("   Profit < IDR 1 juta/bulan, 2022 (%%)   : %.1f%%\n",
            mean(df$profit22 < 1, na.rm = TRUE) * 100))
cat(sprintf("   Profit < IDR 1 juta/bulan, 2024 (%%)   : %.1f%%\n",
            mean(df$profit24 < 1, na.rm = TRUE) * 100))
cat(sprintf("   Profit > IDR 5 juta/bulan, 2022 (%%)   : %.1f%%\n",
            mean(df$profit22 >= 6, na.rm = TRUE) * 100))
cat(sprintf("   Profit > IDR 5 juta/bulan, 2024 (%%)   : %.1f%%\n",
            mean(df$profit24 >= 6, na.rm = TRUE) * 100))

# ── D. Pemasaran dan Formalisasi ──────────────────────────────
cat("\nD. PEMASARAN DAN FORMALISASI\n")
cat(sprintf("   Hybrid marketing 2022 (%%)              : %.1f%%\n",
            mean(df$mkt22 == "Hybrid", na.rm = TRUE) * 100))
cat(sprintf("   Hybrid marketing 2024 (%%)              : %.1f%%\n",
            mean(df$mkt24 == "Hybrid", na.rm = TRUE) * 100))
cat(sprintf("   Offline-only 2022 (%%)                  : %.1f%%\n",
            mean(df$mkt22 == "Offline-only", na.rm = TRUE) * 100))
cat(sprintf("   Offline-only 2024 (%%)                  : %.1f%%\n",
            mean(df$mkt24 == "Offline-only", na.rm = TRUE) * 100))
cat(sprintf("   Memiliki izin usaha, 2022 (%%)          : %.1f%%\n",
            mean(df$licensed22, na.rm = TRUE) * 100))
cat(sprintf("   Memiliki izin usaha, 2024 (%%)          : %.1f%%\n",
            mean(df$licensed24, na.rm = TRUE) * 100))

# ── E. Modal dan Kredit ───────────────────────────────────────
cat("\nE. MODAL DAN KREDIT\n")
cat(sprintf("   Modal tabungan sendiri (%%)             : %.1f%%\n",
            mean(df$savings, na.rm = TRUE) * 100))
cat(sprintf("   Akses kredit 2024 (%%)                  : %.1f%%\n",
            mean(df$credit24, na.rm = TRUE) * 100))
cat("\n", GARIS, "\n", sep = "")


# ============================================================
# BAGIAN 6  UJI STATISTIK
# ============================================================

cat("\n")
cat(GARIS, "\n")
cat("UJI STATISTIK\n")
cat(GARIS, "\n")

# ── 6a. McNemar Test ─────────────────────────────────────────
# Menguji apakah proporsi usaha yang Improving berubah secara
# signifikan dari 2022 ke 2024.
#
# PENTING: Analisis dijalankan pada n=179, yaitu mereka yang
# memiliki data kondisi usaha lengkap di ketiga tahun.
# (1 responden memiliki respons tidak terkategorikan di 2023.)

cat("\n6a. McNemar Test: Perubahan Proporsi Improving (2022 → 2024)\n")
cat("    [Menggunakan n=179: data kondisi lengkap 3 tahun]\n")

df_mc <- df %>%
  filter(!is.na(cond22) & !is.na(cond23) & !is.na(cond24)) %>%
  mutate(
    imp22 = as.integer(cond22 == "Improving"),
    imp24 = as.integer(cond24 == "Improving")
  )

mc_tab <- table(df_mc$imp22, df_mc$imp24,
                dnn = c("Improving 2022", "Improving 2024"))
mc_res <- mcnemar.test(mc_tab)

cat(sprintf("    n (data 3 tahun lengkap)               : %d\n", nrow(df_mc)))
cat(sprintf("    Improving 2022                         : %d (%.1f%%)\n",
            sum(df_mc$imp22), mean(df_mc$imp22) * 100))
cat(sprintf("    Improving 2024                         : %d (%.1f%%)\n",
            sum(df_mc$imp24), mean(df_mc$imp24) * 100))
cat(sprintf("    McNemar chi-sq = %.2f, p = %.3f\n",
            mc_res$statistic, mc_res$p.value))
cat("    Tabel 2x2 (0 = bukan Improving, 1 = Improving):\n")
print(mc_tab)


# ── 6b. Matriks Transisi 3x3 (2022 → 2024) ───────────────────
cat("\n6b. Matriks Transisi Kondisi Usaha (2022 → 2024)\n")
cat("    [Menggunakan n=179: data kondisi lengkap 3 tahun]\n")

lv <- c("Declining", "Stable", "Improving")

mat_trans <- table(
  `2022` = factor(df_mc$cond22, levels = lv),
  `2024` = factor(df_mc$cond24, levels = lv)
)

cat("\n    Frekuensi (baris = kondisi 2022, kolom = kondisi 2024):\n")
print(mat_trans)

cat("\n    Persentase per baris (% dari total baris):\n")
print(round(prop.table(mat_trans, margin = 1) * 100, 1))


# ── 6c. Wilcoxon Signed-Rank: Profit 2022 vs 2024 ────────────
cat("\n6c. Wilcoxon Signed-Rank Test: Profit Bulanan 2022 vs 2024\n")
cat("    [Uji berpasangan; data yang memiliki profit kedua tahun]\n")

df_wil <- df %>% filter(!is.na(profit22) & !is.na(profit24))
wil_res <- wilcox.test(df_wil$profit24, df_wil$profit22,
                       paired = TRUE, exact = FALSE)

cat(sprintf("    n pasangan lengkap                     : %d\n", nrow(df_wil)))
cat(sprintf("    Median profit 2022                     : IDR %.1f juta\n",
            median(df_wil$profit22)))
cat(sprintf("    Median profit 2024                     : IDR %.1f juta\n",
            median(df_wil$profit24)))
cat(sprintf("    W = %.0f,  p = %.3f\n", wil_res$statistic, wil_res$p.value))


# ── 6d. Chi-square: Gender x Kondisi 2024 ────────────────────
cat("\n6d. Chi-square: Gender x Kondisi Usaha (2024)\n")

tab_gc <- table(
  Gender     = df$gender,
  Kondisi_24 = factor(df$cond24, levels = lv)
)
cs_gc <- chisq.test(tab_gc)
print(tab_gc)
cat(sprintf("    chi-sq = %.2f,  df = %d,  p = %.3f\n",
            cs_gc$statistic, cs_gc$parameter, cs_gc$p.value))


# ── 6e. Kruskal-Wallis: Profit per Kabupaten (2024) ──────────
cat("\n6e. Kruskal-Wallis: Profit per Kabupaten (2024)\n")

df_kw <- df %>% filter(!is.na(profit24))
kw_res <- kruskal.test(profit24 ~ district, data = df_kw)

cat(sprintf("    H(%d) = %.2f,  p = %.3f\n",
            kw_res$parameter, kw_res$statistic, kw_res$p.value))
cat("\n    Median profit per kabupaten (2024, diurutkan):\n")
df_kw %>%
  group_by(district) %>%
  summarise(n = n(),
            median_profit_juta = median(profit24, na.rm = TRUE),
            .groups = "drop") %>%
  arrange(desc(median_profit_juta)) %>%
  print()


# ── 6f. Chi-square: Kabupaten x Kondisi 2024 ─────────────────
cat("\n6f. Chi-square: Kabupaten x Kondisi Usaha (2024)\n")

tab_dc <- table(
  Kabupaten  = df$district,
  Kondisi_24 = factor(df$cond24, levels = lv)
)
cs_dc <- chisq.test(tab_dc)
print(tab_dc)
cat(sprintf("    chi-sq = %.2f,  df = %d,  p = %.3f\n",
            cs_dc$statistic, cs_dc$parameter, cs_dc$p.value))


# ── 6g. Regresi Logistik Ordinal (OLR) ───────────────────────
cat("\n6g. Ordinal Logistic Regression (OLR)\n")
cat("    DV: Kondisi Usaha 2024 (Declining < Stable < Improving)\n")
cat("    Prediktor: female, age_c, savings, credit24, licensed24, local_mkt\n")
cat("\n    Catatan variabel:\n")
cat("    - savings   : 1 jika modal HANYA dari tabungan sendiri,\n")
cat("                  0 jika dari pinjaman/hibah/campuran/tidak menjawab\n")
cat("    - local_mkt : 1 jika lingkup pasar mengandung 'Lokal',\n")
cat("                  0 jika hanya kabupaten/nasional/internasional\n")
cat("    - n = 180 (NA pada Modal22 diperlakukan sebagai savings=0)\n\n")

# Siapkan dataframe OLR
df_olr <- df %>%
  filter(!is.na(cond24)) %>%
  mutate(
    cond24_ord = factor(
      cond24,
      levels  = c("Declining", "Stable", "Improving"),
      ordered = TRUE
    )
  )

# Fit model
m_olr <- polr(
  cond24_ord ~ female + age_c + savings + credit24_f + licensed24_f + local_mkt,
  data   = df_olr,
  Hess   = TRUE,
  method = "logistic"
)

# Koefisien, t-ratio, p-value
sm_olr  <- summary(m_olr)
ct      <- coef(sm_olr)
p_olr   <- pnorm(abs(ct[, "t value"]), lower.tail = FALSE) * 2

cat("    Koefisien (log-odds scale), hanya prediktor:\n")
print(round(cbind(ct[rownames(ct) %in% names(coef(m_olr)), ], p = p_olr[names(coef(m_olr))]), 4))

# Odds Ratio + CI 95%
suppressMessages(ci_olr <- confint(m_olr))

or_table <- data.frame(
  Predictor = names(coef(m_olr)),
  OR        = round(exp(coef(m_olr)), 3),
  CI_lower  = round(exp(ci_olr[, 1]), 3),
  CI_upper  = round(exp(ci_olr[, 2]), 3),
  p_value   = round(p_olr[names(coef(m_olr))], 3),
  row.names = NULL
)

cat("\n    Odds Ratio dan CI 95%:\n")
print(or_table)
cat("    Interpretasi: OR > 1 = lebih mungkin Improving\n")

cat("\n", GARIS, "\n", sep = "")


# ============================================================
# BAGIAN 7  FIGURE 1: ALLUVIAL PLOT TRAJEKTORI KONDISI USAHA
# ============================================================
# Menampilkan perpindahan kondisi usaha tiap responden
# tahun demi tahun: 2022 → 2023 → 2024.
# Lebar aliran proporsional dengan jumlah usaha.

message("\nMembuat Figure 1: Alluvial Plot Trajektori...")

# Data: hanya 179 usaha dengan kondisi lengkap 3 tahun
df_alluv <- df %>%
  filter(!is.na(cond22) & !is.na(cond23) & !is.na(cond24)) %>%
  mutate(
    cond22 = factor(cond22, levels = lv),
    cond23 = factor(cond23, levels = lv),
    cond24 = factor(cond24, levels = lv)
  ) %>%
  count(cond22, cond23, cond24, name = "n")

# Warna: biru = Improving, abu = Stable, merah = Declining
pal_cond <- c(
  "Improving" = "#2C7BB6",
  "Stable"    = "#ABD9E9",
  "Declining" = "#D7191C"
)

fig1 <- ggplot(
  data = df_alluv,
  aes(axis1 = cond22, axis2 = cond23, axis3 = cond24, y = n)
) +
  geom_alluvium(
    aes(fill = cond24),
    width    = 1/3,
    alpha    = 0.72,
    knot.pos = 0.35
  ) +
  geom_stratum(
    width  = 1/3,
    fill   = "grey93",
    colour = "grey40",
    linewidth = 0.35
  ) +
  geom_text(
    stat     = "stratum",
    aes(label = after_stat(stratum)),
    size     = 3.3,
    fontface = "bold",
    colour   = "grey20"
  ) +
  scale_fill_manual(values = pal_cond, name = "Business Condition (2024)") +
  scale_x_discrete(limits = c("2022", "2023", "2024"),
                   expand  = c(0.10, 0.10)) +
  scale_y_continuous(breaks = seq(0, 180, 20)) +
  labs(
    title    = "Figure 1. Trajectories of Business Conditions Among Surviving Enterprises (2022\u20132024)",
    subtitle = paste0(
      "n = ", sum(df_alluv$n), " enterprises with complete data across all three years",
      "  |  McNemar \u03c7\u00b2 = ",
      sprintf("%.2f", mc_res$statistic),
      ", p = ",
      sprintf("%.3f", mc_res$p.value),
      " (Improving 2022 vs 2024)"
    ),
    x = "Survey Year",
    y = "Number of Enterprises"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(colour = "grey40", size = 9.5),
    axis.title         = element_text(face = "bold"),
    legend.position    = "bottom",
    legend.title       = element_text(face = "bold"),
    panel.grid.major.y = element_line(colour = "grey88", linewidth = 0.4)
  )

ggsave(
  filename = "Figure_1_Alluvial.png",
  plot     = fig1,
  width    = 9, height = 6,
  dpi      = 300
)
message("  Tersimpan: Figure_1_Alluvial.png")


# ============================================================
# BAGIAN 8  FIGURE 2: KONDISI USAHA PER KABUPATEN (2024)
# ============================================================
# Stacked bar chart persentase per kabupaten.
# Urutan kabupaten: dari % Improving tertinggi ke terendah.

message("\nMembuat Figure 2: Kondisi per Kabupaten...")

# Hitung persentase kondisi per kabupaten
fig2_data <- df %>%
  filter(!is.na(cond24) & !is.na(district)) %>%
  count(district, cond24) %>%
  group_by(district) %>%
  mutate(pct = n / sum(n)) %>%
  ungroup() %>%
  mutate(cond24 = factor(cond24, levels = lv))

# Urutan kabupaten berdasarkan % Improving (ascending agar
# coord_flip menaruh yang terbesar di atas)
order_kab <- fig2_data %>%
  filter(cond24 == "Improving") %>%
  arrange(pct) %>%
  pull(district)

fig2_data <- mutate(fig2_data,
                    district = factor(district, levels = order_kab))

fig2 <- ggplot(
  data = fig2_data,
  aes(x    = district,
      y    = pct,
      fill = fct_rev(cond24))   # Improving di bagian atas bar
) +
  geom_col(width = 0.70) +
  geom_text(
    aes(label = ifelse(pct >= 0.06,
                       paste0(round(pct * 100), "%"), "")),
    position = position_stack(vjust = 0.5),
    colour   = "white",
    size     = 3.4,
    fontface = "bold"
  ) +
  scale_fill_manual(
    values = pal_cond,
    breaks = lv,
    name   = "Business\nCondition (2024)"
  ) +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  coord_flip() +
  labs(
    title    = "Figure 2. Business Condition by District in 2024",
    subtitle = paste0(
      "Ordered by % Improving (highest at top)  |  ",
      sprintf("Kruskal-Wallis on monthly profit: H(%d) = %.2f, p = %.3f",
              kw_res$parameter, kw_res$statistic, kw_res$p.value)
    ),
    x = NULL,
    y = "Share of Enterprises"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(colour = "grey40", size = 9.5),
    axis.title.x       = element_text(face = "bold"),
    legend.position    = "bottom",
    legend.title       = element_text(face = "bold"),
    panel.grid.major.x = element_line(colour = "grey88", linewidth = 0.4)
  )

ggsave(
  filename = "Figure_2_District.png",
  plot     = fig2,
  width    = 8, height = 5.5,
  dpi      = 300
)
message("  Tersimpan: Figure_2_District.png")


# ============================================================
# BAGIAN 9  FIGURE 3: FOREST PLOT OLR
# ============================================================
# Menampilkan Odds Ratio + CI 95% dari model OLR.
# OR > 1 = lebih cenderung ke kondisi lebih baik (Improving).

message("\nMembuat Figure 3: Forest Plot OLR...")

# Label deskriptif untuk setiap prediktor
label_map <- c(
  "female"       = "Female gender",
  "age_c"        = "Age (standardized)",
  "savings"      = "Personal savings\n(capital source)",
  "credit24_f"   = "Credit access\n(2024)",
  "licensed24_f" = "Business licence\n(2024)",
  "local_mkt"    = "Local market scope\n(village/sub-district only)"
)

# Susun dataframe untuk plot
fig3_data <- or_table %>%
  filter(Predictor %in% names(label_map)) %>%
  mutate(
    label = label_map[Predictor],
    label = factor(label, levels = label_map[or_table$Predictor[or_table$Predictor %in% names(label_map)]]),
    sig   = case_when(
      p_value < 0.05 ~ "p < .05",
      p_value < 0.10 ~ "p < .10",
      TRUE           ~ "p >= .10"
    ),
    sig   = factor(sig, levels = c("p < .05", "p < .10", "p >= .10"))
  ) %>%
  arrange(OR)

pal_sig <- c(
  "p < .05"  = "#D7191C",
  "p < .10"  = "#E08214",
  "p >= .10" = "#4393C3"
)

fig3 <- ggplot(
  data = fig3_data,
  aes(x = OR, y = reorder(label, OR), colour = sig)
) +
  # Referensi OR = 1
  geom_vline(xintercept = 1, linetype = "dashed",
             colour = "grey50", linewidth = 0.55) +
  # Error bar CI 95%
  geom_errorbarh(
    aes(xmin = CI_lower, xmax = CI_upper),
    height    = 0.22,
    linewidth = 0.85
  ) +
  # Titik OR
  geom_point(size = 4.0) +
  # Teks nilai OR dan p
  geom_text(
    aes(label = sprintf("OR = %.2f\np = .%03.0f", OR, p_value * 1000)),
    hjust      = -0.15,
    size       = 2.85,
    colour     = "grey25",
    lineheight = 0.88
  ) +
  scale_colour_manual(
    values = pal_sig,
    name   = "Significance"
  ) +
  scale_x_log10(
    limits = c(0.10, 5.0),
    breaks = c(0.1, 0.25, 0.5, 1, 2, 3, 4),
    labels = c("0.10", "0.25", "0.50", "1.00", "2.00", "3.00", "4.00")
  ) +
  labs(
    title    = "Figure 3. Predictors of Better Business Condition (2024)",
    subtitle = paste0(
      "Ordinal Logistic Regression (proportional odds model)  |  ",
      "n = 180  |  OR > 1 = higher odds of Improving  |  ",
      "Bars = 95% CI"
    ),
    x = "Odds Ratio (log scale)",
    y = NULL
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold", size = 12),
    plot.subtitle      = element_text(colour = "grey40", size = 9.5),
    axis.title.x       = element_text(face = "bold"),
    legend.position    = "bottom",
    legend.title       = element_text(face = "bold"),
    panel.grid.major.y = element_line(colour = "grey88", linewidth = 0.4),
    plot.margin        = margin(8, 70, 8, 8)
  )

ggsave(
  filename = "Figure_3_Forest_OLR.png",
  plot     = fig3,
  width    = 9, height = 5.5,
  dpi      = 300
)
message("  Tersimpan: Figure_3_Forest_OLR.png")


# ============================================================
# BAGIAN 10  RINGKASAN AKHIR
# ============================================================

cat("\n")
cat(GARIS, "\n")
cat("ANALISIS SELESAI\n")
cat(GARIS, "\n")
cat("File gambar yang dihasilkan:\n")
cat("  - Figure_1_Alluvial.png\n")
cat("  - Figure_2_District.png\n")
cat("  - Figure_3_Forest_OLR.png\n")
cat("\nLokasi penyimpanan:\n")
cat(" ", getwd(), "\n")
cat(GARIS, "\n")

cat("\nRingkasan angka kunci yang dilaporkan dalam paper:\n")
cat(sprintf("  McNemar (Improving 2022 vs 2024)       : chi-sq=%.2f, p=%.3f\n",
            mc_res$statistic, mc_res$p.value))
cat(sprintf("  Kruskal-Wallis profit per kabupaten    : H=%.2f, p=%.3f\n",
            kw_res$statistic, kw_res$p.value))
cat(sprintf("  Chi-sq kabupaten x kondisi (2024)      : chi-sq=%.2f, p=%.3f\n",
            cs_dc$statistic, cs_dc$p.value))
cat(sprintf("  Wilcoxon profit 2022 vs 2024           : W=%.0f, p=%.3f\n",
            wil_res$statistic, wil_res$p.value))
cat(sprintf("  OLR: local_mkt  OR=%.3f, p=%.3f\n",
            or_table$OR[or_table$Predictor == "local_mkt"],
            or_table$p_value[or_table$Predictor == "local_mkt"]))
cat(sprintf("  OLR: savings    OR=%.3f, p=%.3f\n",
            or_table$OR[or_table$Predictor == "savings"],
            or_table$p_value[or_table$Predictor == "savings"]))


# ============================================================
# LAMPIRAN A  EKSPOR KE PDF (opsional)
# ============================================================
# Hapus tanda # di bawah ini jika ingin menyimpan dalam PDF.

# ggsave("Figure_1_Alluvial.pdf",    fig1, width=9,   height=6,   device="pdf")
# ggsave("Figure_2_District.pdf",    fig2, width=8,   height=5.5, device="pdf")
# ggsave("Figure_3_Forest_OLR.pdf",  fig3, width=9,   height=5.5, device="pdf")


# ============================================================
# LAMPIRAN B  UJI ASUMSI PROPORTIONAL ODDS (opsional)
# ============================================================
# Uji Brant menguji apakah asumsi proportional odds terpenuhi.
# H0: asumsi terpenuhi → diharapkan p > 0.05 untuk model valid.

# install.packages("brant")   # instal jika belum ada
# library(brant)
# brant(m_olr)


# ============================================================
# LAMPIRAN C  EKSPLORASI TAMBAHAN
# ============================================================

# ── C1. Distribusi profit per tahun (long format) ─────────────
# profit_long <- df %>%
#   dplyr::select(district, gender, profit22, profit23, profit24) %>%
#   pivot_longer(
#     cols      = c(profit22, profit23, profit24),
#     names_to  = "tahun",
#     values_to = "profit"
#   ) %>%
#   mutate(tahun = recode(tahun,
#     profit22 = "2022", profit23 = "2023", profit24 = "2024")) %>%
#   filter(!is.na(profit))
#
# profit_long %>%
#   group_by(tahun) %>%
#   summarise(
#     n      = n(),
#     median = median(profit),
#     mean   = round(mean(profit), 2),
#     pct_lt1 = round(mean(profit < 1) * 100, 1)
#   )

# ── C2. Distribusi sumber modal ───────────────────────────────
# table(df$modal22_cat, useNA = "always")

# ── C3. Perubahan lingkup pasar 2022 → 2024 ──────────────────
# cat("Lokal 2022:", mean(df$local22)*100, "%\n")
# cat("Lokal 2024:", mean(df$local_mkt)*100, "%\n")
