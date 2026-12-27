# ============================================================
# UJIAN PRAKTIKUM PENGANTAR SAINS DATA 2026
# PAKET B - NOMOR 1 SAMPAI 4
# Dataset: Mall Customers
# Bahasa: R
# ============================================================

# ============================================================
# 1. PERSIAPAN PACKAGE DAN FOLDER OUTPUT
# ============================================================

packages <- c("ggplot2", "dplyr", "readr", "cluster")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
  }
}

library(ggplot2)
library(dplyr)
library(readr)
library(cluster)

set.seed(123)

# Folder output dibuat otomatis pada working directory aktif
if (!dir.exists("output")) {
  dir.create("output", recursive = TRUE)
}

# ============================================================
# NOMOR 1. DATA COLLECTION DAN EXPLORATORY DATA ANALYSIS (EDA)
# ============================================================

# 1.1 Membaca dataset langsung dari URL GitHub
url_dataset <- paste0(
  "https://raw.githubusercontent.com/",
  "gakudo-ai/open-datasets/refs/heads/main/Mall_Customers.csv"
)

data_awal <- read_csv(
  url_dataset,
  show_col_types = FALSE
)

cat("\n============================================\n")
cat("NOMOR 1 - DATA COLLECTION DAN EDA\n")
cat("============================================\n")

# 1.2 Menampilkan lima baris pertama
cat("\nA. Lima baris pertama dataset:\n")
print(head(data_awal, 5))

# 1.3 Menampilkan dimensi dataset
cat("\nB. Dimensi dataset:\n")
cat("Jumlah baris :", nrow(data_awal), "\n")
cat("Jumlah kolom :", ncol(data_awal), "\n")

dimensi <- data.frame(
  Keterangan = c("Jumlah baris", "Jumlah kolom"),
  Nilai = c(nrow(data_awal), ncol(data_awal))
)

write_csv(dimensi, "output/nomor1_dimensi_dataset.csv")

# 1.4 Menampilkan struktur dan tipe data
cat("\nC. Struktur dataset:\n")
str(data_awal)

tipe_data <- data.frame(
  Variabel = names(data_awal),
  Tipe_Data = sapply(data_awal, function(x) class(x)[1])
)

print(tipe_data)
write_csv(tipe_data, "output/nomor1_tipe_data.csv")

# 1.5 Memeriksa missing value
cat("\nD. Pemeriksaan missing value:\n")

missing_value <- data.frame(
  Variabel = names(data_awal),
  Jumlah_Missing = sapply(data_awal, function(x) sum(is.na(x)))
)

print(missing_value)
cat("Total missing value:", sum(is.na(data_awal)), "\n")

write_csv(missing_value, "output/nomor1_missing_value.csv")

# 1.6 Memeriksa duplikasi
cat("\nE. Pemeriksaan data duplikat:\n")

jumlah_duplikat <- sum(duplicated(data_awal))
cat("Jumlah baris duplikat:", jumlah_duplikat, "\n")

duplikasi <- data.frame(
  Keterangan = "Jumlah baris duplikat",
  Jumlah = jumlah_duplikat
)

write_csv(duplikasi, "output/nomor1_duplikasi.csv")

# 1.7 Ringkasan statistik seluruh variabel
cat("\nF. Ringkasan statistik dataset:\n")
print(summary(data_awal))

# Statistik deskriptif variabel numerik
data_numerik_eda <- data_awal %>%
  select(where(is.numeric))

statistik <- data.frame(
  Variabel = names(data_numerik_eda),
  Jumlah = sapply(data_numerik_eda, function(x) sum(!is.na(x))),
  Mean = sapply(data_numerik_eda, function(x) mean(x, na.rm = TRUE)),
  Median = sapply(data_numerik_eda, function(x) median(x, na.rm = TRUE)),
  Minimum = sapply(data_numerik_eda, function(x) min(x, na.rm = TRUE)),
  Maksimum = sapply(data_numerik_eda, function(x) max(x, na.rm = TRUE)),
  Standar_Deviasi = sapply(data_numerik_eda, function(x) sd(x, na.rm = TRUE))
)

cat("\nTabel statistik deskriptif:\n")
print(statistik)
write_csv(statistik, "output/nomor1_statistik_deskriptif.csv")

# 1.8 Visualisasi distribusi usia
p_usia <- ggplot(data_awal, aes(x = Age)) +
  geom_histogram(
    bins = 20,
    fill = "steelblue",
    color = "white",
    na.rm = TRUE
  ) +
  labs(
    title = "Distribusi Usia Pelanggan",
    x = "Usia (tahun)",
    y = "Frekuensi"
  ) +
  theme_minimal(base_size = 12)

print(p_usia)

ggsave(
  "output/nomor1_distribusi_usia.png",
  plot = p_usia,
  width = 8,
  height = 5,
  dpi = 300
)

# 1.9 Visualisasi distribusi pendapatan tahunan
p_pendapatan <- ggplot(data_awal, aes(x = `Annual Income (k$)`)) +
  geom_histogram(
    bins = 20,
    fill = "darkorange",
    color = "white",
    na.rm = TRUE
  ) +
  labs(
    title = "Distribusi Pendapatan Tahunan Pelanggan",
    x = "Annual Income (k$)",
    y = "Frekuensi"
  ) +
  theme_minimal(base_size = 12)

print(p_pendapatan)

ggsave(
  "output/nomor1_distribusi_pendapatan.png",
  plot = p_pendapatan,
  width = 8,
  height = 5,
  dpi = 300
)

# 1.10 Visualisasi distribusi spending score
p_spending <- ggplot(data_awal, aes(x = `Spending Score (1-100)`)) +
  geom_histogram(
    bins = 20,
    fill = "seagreen",
    color = "white",
    na.rm = TRUE
  ) +
  labs(
    title = "Distribusi Spending Score Pelanggan",
    x = "Spending Score (1-100)",
    y = "Frekuensi"
  ) +
  theme_minimal(base_size = 12)

print(p_spending)

ggsave(
  "output/nomor1_distribusi_spending_score.png",
  plot = p_spending,
  width = 8,
  height = 5,
  dpi = 300
)

# 1.11 Matriks korelasi variabel numerik yang relevan
# CustomerID tidak disertakan karena hanya merupakan identitas pelanggan.
fitur <- c("Age", "Annual Income (k$)", "Spending Score (1-100)")

kolom_tidak_ada <- setdiff(fitur, names(data_awal))
if (length(kolom_tidak_ada) > 0) {
  stop(paste(
    "Kolom fitur tidak ditemukan:",
    paste(kolom_tidak_ada, collapse = ", ")
  ))
}

data_numerik_fitur <- data_awal %>%
  select(all_of(fitur))

matriks_korelasi <- cor(
  data_numerik_fitur,
  use = "pairwise.complete.obs"
)

cat("\nG. Matriks korelasi:\n")
print(round(matriks_korelasi, 3))

write_csv(
  data.frame(Variabel = rownames(matriks_korelasi), matriks_korelasi),
  "output/nomor1_matriks_korelasi.csv"
)

# Heatmap korelasi
korelasi_long <- as.data.frame(as.table(matriks_korelasi))
names(korelasi_long) <- c("Variabel_1", "Variabel_2", "Korelasi")

p_korelasi <- ggplot(
  korelasi_long,
  aes(x = Variabel_1, y = Variabel_2, fill = Korelasi)
) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Korelasi, 2)), size = 4) +
  scale_fill_gradient2(
    low = "firebrick",
    mid = "white",
    high = "steelblue",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Matriks Korelasi Variabel Numerik",
    x = NULL,
    y = NULL,
    fill = "Korelasi"
  ) +
  theme_minimal(base_size = 11) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

print(p_korelasi)

ggsave(
  "output/nomor1_matriks_korelasi.png",
  plot = p_korelasi,
  width = 9,
  height = 6,
  dpi = 300
)

cat("\nNOMOR 1 SELESAI\n")

# ============================================================
# NOMOR 2. PREPROCESSING DAN FEATURE SELECTION
# ============================================================

cat("\n============================================\n")
cat("NOMOR 2 - PREPROCESSING DAN FEATURE SELECTION\n")
cat("============================================\n")

# 2.1 Menghapus baris duplikat
data_bersih <- data_awal %>%
  distinct()

cat("\nJumlah baris sebelum penghapusan duplikat:", nrow(data_awal), "\n")
cat("Jumlah baris setelah penghapusan duplikat:", nrow(data_bersih), "\n")
cat("Jumlah duplikat tersisa:", sum(duplicated(data_bersih)), "\n")

# 2.2 Menangani missing value pada fitur yang digunakan
# Nilai numerik yang hilang diganti dengan median masing-masing fitur.
for (kolom in fitur) {
  if (any(is.na(data_bersih[[kolom]]))) {
    nilai_median <- median(data_bersih[[kolom]], na.rm = TRUE)

    if (is.na(nilai_median)) {
      stop(paste("Seluruh nilai pada kolom", kolom, "kosong."))
    }

    data_bersih[[kolom]][is.na(data_bersih[[kolom]])] <- nilai_median
  }
}

cat("\nMissing value setelah penanganan pada fitur:\n")
print(colSums(is.na(data_bersih[, fitur])))

# Memastikan fitur clustering tidak memiliki missing value
if (anyNA(data_bersih[, fitur])) {
  stop("Masih terdapat missing value pada fitur clustering.")
}

# 2.3 Seleksi fitur
# CustomerID dan Gender tidak digunakan sebagai fitur clustering.
data_fitur <- data_bersih %>%
  select(all_of(fitur))

cat("\nFitur yang digunakan untuk clustering:\n")
print(names(data_fitur))
cat("CustomerID tidak digunakan sebagai fitur clustering.\n")

# 2.4 Standardisasi menggunakan Z-score
data_standar <- as.data.frame(scale(data_fitur))
names(data_standar) <- fitur

cat("\nRingkasan data setelah standardisasi:\n")
print(summary(data_standar))

cat("\nRata-rata setelah standardisasi:\n")
print(sapply(data_standar, mean))

cat("\nStandar deviasi setelah standardisasi:\n")
print(sapply(data_standar, sd))

# 2.5 Menyimpan hasil preprocessing
write_csv(data_bersih, "output/mall_customer_cleaned.csv")
write_csv(data_fitur, "output/mall_customer_selected_features.csv")
write_csv(data_standar, "output/mall_customer_standardized.csv")

# Menyimpan CustomerID untuk identifikasi, bukan sebagai fitur model.
data_standar_dengan_id <- data.frame(
  CustomerID = data_bersih$CustomerID,
  data_standar,
  check.names = FALSE
)

write_csv(
  data_standar_dengan_id,
  "output/mall_customer_standardized_with_id.csv"
)

cat("\nJumlah observasi setelah preprocessing:", nrow(data_bersih), "\n")
cat("Jumlah fitur yang digunakan:", length(fitur), "\n")
cat("NOMOR 2 SELESAI\n")

# ============================================================
# NOMOR 3. PENERAPAN CLUSTERING K-MEANS
# ============================================================

cat("\n============================================\n")
cat("NOMOR 3 - K-MEANS CLUSTERING\n")
cat("============================================\n")

# 3.1 Menyiapkan data clustering
data_cluster <- as.data.frame(data_standar)

if (anyNA(data_cluster)) {
  stop("Data standardisasi masih mengandung missing value.")
}

# 3.2 Menguji K = 2, 3, 4, 5, dan 6
nilai_k <- 2:6

hasil_evaluasi <- data.frame(
  K = integer(),
  WSS = numeric(),
  Silhouette = numeric()
)

jarak_data <- dist(data_cluster)

for (k in nilai_k) {
  set.seed(123)

  model <- kmeans(
    data_cluster,
    centers = k,
    nstart = 25
  )

  sil <- silhouette(model$cluster, jarak_data)
  rata_sil <- mean(sil[, "sil_width"])

  hasil_evaluasi <- rbind(
    hasil_evaluasi,
    data.frame(
      K = k,
      WSS = model$tot.withinss,
      Silhouette = rata_sil
    )
  )
}

cat("\n===== HASIL EVALUASI K-MEANS =====\n")
print(hasil_evaluasi)

write_csv(
  hasil_evaluasi,
  "output/nomor3_evaluasi_kmeans.csv"
)

# 3.3 Visualisasi Elbow Method
grafik_elbow <- ggplot(
  hasil_evaluasi,
  aes(x = K, y = WSS)
) +
  geom_line(linewidth = 1, color = "#2878B5") +
  geom_point(size = 3, color = "#D9534F") +
  scale_x_continuous(breaks = nilai_k) +
  labs(
    title = "Elbow Method - K-Means",
    subtitle = "Perbandingan total within-cluster sum of squares",
    x = "Jumlah Cluster (K)",
    y = "Total Within-Cluster Sum of Squares"
  ) +
  theme_minimal(base_size = 12)

print(grafik_elbow)

ggsave(
  "output/nomor3_elbow_method.png",
  plot = grafik_elbow,
  width = 8,
  height = 5,
  dpi = 300
)

# 3.4 Visualisasi Silhouette Score
grafik_silhouette <- ggplot(
  hasil_evaluasi,
  aes(x = K, y = Silhouette)
) +
  geom_line(linewidth = 1, color = "#2E8B57") +
  geom_point(size = 3, color = "#D9534F") +
  scale_x_continuous(breaks = nilai_k) +
  labs(
    title = "Silhouette Score - K-Means",
    subtitle = "Semakin tinggi nilai silhouette, semakin baik pemisahan cluster",
    x = "Jumlah Cluster (K)",
    y = "Rata-rata Silhouette Score"
  ) +
  theme_minimal(base_size = 12)

print(grafik_silhouette)

ggsave(
  "output/nomor3_silhouette_score.png",
  plot = grafik_silhouette,
  width = 8,
  height = 5,
  dpi = 300
)

# 3.5 Menentukan jumlah cluster terbaik berdasarkan Silhouette Score
k_terbaik <- hasil_evaluasi$K[
  which.max(hasil_evaluasi$Silhouette)
]

cat(
  "\nJumlah cluster terbaik berdasarkan Silhouette Score:",
  k_terbaik,
  "\n"
)

# 3.6 Membentuk model K-Means final
set.seed(123)

model_final <- kmeans(
  data_cluster,
  centers = k_terbaik,
  nstart = 25
)

# Menambahkan label cluster pada data asli
data_hasil_cluster <- data_bersih %>%
  mutate(Cluster = factor(model_final$cluster))

cat("\n===== JUMLAH ANGGOTA SETIAP CLUSTER =====\n")

jumlah_anggota <- data_hasil_cluster %>%
  count(Cluster, name = "Jumlah_Anggota")

print(jumlah_anggota)

cat("\n===== PUSAT CLUSTER (DATA TERSTANDARDISASI) =====\n")
print(model_final$centers)

write_csv(
  jumlah_anggota,
  "output/nomor3_jumlah_anggota_cluster.csv"
)

# Simpan hasil clustering
write_csv(
  data_hasil_cluster,
  "output/mall_customer_clustered.csv"
)

cat("\nNOMOR 3 SELESAI\n")

# ============================================================
# NOMOR 4. VISUALISASI DAN EKSPOR HASIL CLUSTERING
# ============================================================

cat("\n============================================\n")
cat("NOMOR 4 - VISUALISASI DAN EKSPOR HASIL\n")
cat("============================================\n")

# 4.1 Menyiapkan data hasil clustering
# Label cluster berasal dari model K-Means final pada Nomor 3.
data_hasil_cluster <- data_bersih %>%
  mutate(Cluster = factor(model_final$cluster))

# 4.2 Menghitung profil setiap cluster berdasarkan nilai asli
profil_cluster <- data_hasil_cluster %>%
  group_by(Cluster) %>%
  summarise(
    Jumlah_Anggota = n(),
    Rata_Rata_Usia = mean(Age, na.rm = TRUE),
    Rata_Rata_Pendapatan = mean(`Annual Income (k$)`, na.rm = TRUE),
    Rata_Rata_Spending_Score = mean(`Spending Score (1-100)`, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n===== PROFIL SETIAP CLUSTER =====\n")
print(profil_cluster)

# 4.3 SCATTER PLOT HASIL CLUSTERING
# Sumbu X menunjukkan pendapatan tahunan.
# Sumbu Y menunjukkan spending score.
# Warna titik menunjukkan cluster masing-masing pelanggan.
# Tanda silang menunjukkan pusat/rata-rata setiap cluster pada grafik.

grafik_cluster <- ggplot(
  data_hasil_cluster,
  aes(
    x = `Annual Income (k$)`,
    y = `Spending Score (1-100)`,
    color = Cluster
  )
) +
  geom_point(
    size = 3,
    alpha = 0.8
  ) +
  geom_point(
    data = profil_cluster,
    aes(
      x = Rata_Rata_Pendapatan,
      y = Rata_Rata_Spending_Score,
      color = Cluster
    ),
    inherit.aes = FALSE,
    shape = 4,
    size = 6,
    stroke = 2
  ) +
  labs(
    title = "Scatter Plot Hasil K-Means Clustering",
    subtitle = paste(
      "Pengelompokan pelanggan berdasarkan pendapatan dan spending score | K =",
      k_terbaik
    ),
    x = "Annual Income (k$)",
    y = "Spending Score (1-100)",
    color = "Cluster",
    caption = "Titik = pelanggan; tanda silang = rata-rata cluster pada dua variabel yang ditampilkan."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

# Menampilkan scatter plot pada panel Plots RStudio
print(grafik_cluster)

# Menyimpan scatter plot dalam format PNG
ggsave(
  filename = "output/nomor4_scatter_plot_clustering.png",
  plot = grafik_cluster,
  width = 10,
  height = 7,
  dpi = 300
)

# 4.4 Menyimpan profil cluster ke CSV
write_csv(
  profil_cluster,
  "output/nomor4_profil_cluster.csv"
)

# 4.5 Menyimpan seluruh data beserta label cluster ke CSV
write_csv(
  data_hasil_cluster,
  "output/mall_customer_clustered.csv"
)

cat("\n===== EKSPOR HASIL NOMOR 4 =====\n")
cat("1. output/nomor4_scatter_plot_clustering.png\n")
cat("2. output/nomor4_profil_cluster.csv\n")
cat("3. output/mall_customer_clustered.csv\n")

cat("\nNOMOR 4 SELESAI\n")

# ============================================================
# RINGKASAN AKHIR DAN PEMERIKSAAN OUTPUT
# ============================================================

cat("\n============================================\n")
cat("RINGKASAN AKHIR PAKET B\n")
cat("============================================\n")

cat("Jumlah observasi awal       :", nrow(data_awal), "\n")
cat("Jumlah observasi akhir      :", nrow(data_hasil_cluster), "\n")
cat("Jumlah fitur clustering     :", length(fitur), "\n")
cat("Fitur yang digunakan        :", paste(fitur, collapse = ", "), "\n")
cat("Jumlah cluster terpilih     :", k_terbaik, "\n")

# Daftar seluruh file output yang diharapkan
daftar_file <- c(
  "output/nomor1_dimensi_dataset.csv",
  "output/nomor1_tipe_data.csv",
  "output/nomor1_missing_value.csv",
  "output/nomor1_duplikasi.csv",
  "output/nomor1_statistik_deskriptif.csv",
  "output/nomor1_distribusi_usia.png",
  "output/nomor1_distribusi_pendapatan.png",
  "output/nomor1_distribusi_spending_score.png",
  "output/nomor1_matriks_korelasi.csv",
  "output/nomor1_matriks_korelasi.png",
  "output/mall_customer_cleaned.csv",
  "output/mall_customer_selected_features.csv",
  "output/mall_customer_standardized.csv",
  "output/mall_customer_standardized_with_id.csv",
  "output/nomor3_evaluasi_kmeans.csv",
  "output/nomor3_elbow_method.png",
  "output/nomor3_silhouette_score.png",
  "output/nomor3_jumlah_anggota_cluster.csv",
  "output/mall_customer_clustered.csv",
  "output/nomor4_scatter_plot_clustering.png",
  "output/nomor4_profil_cluster.csv"
)

status_file <- data.frame(
  Nama_File = basename(daftar_file),
  Status = ifelse(
    file.exists(daftar_file),
    "Berhasil",
    "Belum Tersedia"
  )
)

cat("\n===== STATUS FILE OUTPUT =====\n")
print(status_file)

jumlah_berhasil <- sum(file.exists(daftar_file))
jumlah_gagal <- sum(!file.exists(daftar_file))

cat("\nJumlah file yang diharapkan :", length(daftar_file), "\n")
cat("Jumlah file berhasil       :", jumlah_berhasil, "\n")
cat("Jumlah file belum tersedia :", jumlah_gagal, "\n")

if (jumlah_gagal == 0) {
  cat("\nSTATUS: SELURUH FILE OUTPUT BERHASIL DIBUAT.\n")
} else {
  cat("\nSTATUS: MASIH ADA FILE OUTPUT YANG BELUM TERSEDIA.\n")
}

cat("\n============================================\n")
cat("PROGRAM PAKET B NOMOR 1-4 SELESAI\n")
cat("============================================\n")
