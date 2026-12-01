# Membaca data dan memeriksa struktur
# Memanggil package
library(readxl)
library(dplyr)
library(stringr)
library(sf)
library(ggplot2)
library(tidyr)
library(readr)
library(ggrepel)

# Membaca data Excel
data <- read_excel(
  "C:/Users/MyBook Hype AMD/Downloads/Data Gabungan Projek Visualisasi Data.xlsx",
  sheet = "Sheet1"
)

# Melihat struktur data
str(data)
# Mengubah variabel menjadi numerik
data$`Persentase Penduduk Miskin` <- as.numeric(
  data$`Persentase Penduduk Miskin`
)

data$`Persentase Sanitasi Layak` <- as.numeric(
  data$`Persentase Sanitasi Layak`
)
# Memeriksa tipe data
str(data)
# Melihat 6 baris pertama
head(data)
# Melihat jumlah baris dan kolom
dim(data)
# Melihat nama variabel
names(data)
# Melihat ringkasan data
summary(data)


#Memeriksa kelengkapan data (missing value)
# Memeriksa jumlah missing value setiap variabel
colSums(is.na(data))
# Memeriksa total missing value
sum(is.na(data))
# Menampilkan baris yang memiliki missing value
data[!complete.cases(data), ]
# Menghitung persentase missing value
colMeans(is.na(data)) * 100


#Memeriksa data duplikat
# Memeriksa seluruh baris yang duplikat
data[duplicated(data), ]
# Menghitung jumlah baris duplikat
sum(duplicated(data))
# Memeriksa duplikasi berdasarkan nama provinsi
data %>%
  count(Provinsi) %>%
  filter(n > 1)


#Memeriksa tipe data dan format variabel
# Memeriksa tipe data setiap variabel
sapply(data, class)
# Memeriksa apakah variabel numerik sudah benar
is.numeric(data$`Persentase Penduduk Miskin`)
is.numeric(data$`Persentase Sanitasi Layak`)
# Memeriksa format nama provinsi
unique(data$Provinsi)


#Memeriksa nilai yang tidak wajar
# Memeriksa nilai persentase penduduk miskin
data %>%
  filter(
    `Persentase Penduduk Miskin` < 0 |
      `Persentase Penduduk Miskin` > 100
  )
# Memeriksa nilai persentase sanitasi layak
data %>%
  filter(
    `Persentase Sanitasi Layak` < 0 |
      `Persentase Sanitasi Layak` > 100
  )
# Melihat nilai minimum dan maksimum
range(data$`Persentase Penduduk Miskin`, na.rm = TRUE)
range(data$`Persentase Sanitasi Layak`, na.rm = TRUE)


#Melakukan Pembersihan Data
# Membuat salinan data awal
data_bersih <- data
# Membersihkan spasi pada nama provinsi
data_bersih$Provinsi <- str_trim(data_bersih$Provinsi)
# Menghapus baris yang seluruh variabelnya kosong
data_bersih <- data_bersih %>%
  filter(!if_all(everything(), is.na))
# Menghapus baris duplikat yang identik
data_bersih <- data_bersih %>%
  distinct()
# Memeriksa hasil pembersihan
head(data_bersih)
# Memeriksa kembali jumlah baris dan kolom
dim(data_bersih)
# Memeriksa kembali missing value
colSums(is.na(data_bersih))
# Memeriksa kembali duplikasi
sum(duplicated(data_bersih))


#Memeriksa Konsistensi Periode Cakupan Wilayah
# Memeriksa jumlah provinsi
length(unique(data_bersih$Provinsi))
# Memeriksa daftar provinsi
sort(unique(data_bersih$Provinsi))
# Memeriksa apakah ada nama provinsi kosong
data_bersih %>%
  filter(is.na(Provinsi) | Provinsi == "")

# hasil pembersihan harus 38 provinsi tanpa NA dan duplikat
stopifnot(nrow(data_bersih) == 38,
          !anyNA(data_bersih),
          !any(duplicated(data_bersih$Provinsi)))

# Nama variabel dipendekkan agar kode grafik mudah dibaca
dat <- data_bersih |>
  transmute(provinsi  = Provinsi,
            p0        = `Persentase Penduduk Miskin`,
            sanitasi  = `Persentase Sanitasi Layak`)

dir.create("hasil_visualisasi_final", showWarnings = FALSE)

# Palet warna dan tema 
tema_peta <- theme_void(base_size = 13) +
  theme(
    plot.title = element_text(
      size = 17, face = "bold",
      colour = "#26336B"),
    plot.subtitle = element_text(
      size = 11, colour = "gray40"),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.caption = element_text(
      colour = "gray50", hjust = 1),
    plot.margin = margin(15, 15, 15, 15)
  )

# V1. CHOROPLETH MAP: Persentase Penduduk Miskin 
indo_sf <- st_read("C:/Users/MyBook Hype AMD/Downloads/indonesia-38-provinces.geojson", quiet = TRUE) |>
  st_make_valid()
stopifnot(nrow(indo_sf) == 38)

# Standardisasi nama wilayah (Materi 12: rapikan_nama)
rapikan_nama <- function(x) {
  x <- tolower(x)
  x <- trimws(x)
  x <- gsub("\\s+", " ", x)
  x <- gsub("daerah istimewa", "di", x)   # peta: Daerah Istimewa Yogyakarta
  return(x)
}
dat <- dat |> mutate(kode_wilayah = rapikan_nama(provinsi))
indo_kode <- indo_sf |> mutate(kode_wilayah = rapikan_nama(PROVINSI))

# Validasi pencocokan (harus kosong)
tidak_cocok_peta <- indo_kode |>
  st_drop_geometry() |>
  anti_join(dat, by = "kode_wilayah") |>
  select(PROVINSI, kode_wilayah)
print(tidak_cocok_peta)
tidak_cocok_data <- dat |>
  anti_join(st_drop_geometry(indo_kode), by = "kode_wilayah") |>
  select(provinsi, kode_wilayah)
print(tidak_cocok_data)

peta_bps <- indo_kode |>
  select(kode_wilayah) |>
  left_join(dat, by = "kode_wilayah")
stopifnot(nrow(peta_bps) == 38, !anyNA(peta_bps$p0))

# Label nama provinsi + nilai P0 di dalam poligon
titik_label <- suppressWarnings(st_point_on_surface(peta_bps))
koord <- st_coordinates(titik_label)
label_peta <- peta_bps |>
  st_drop_geometry() |>
  mutate(x = koord[, 1], y = koord[, 2],
         teks = paste0(provinsi, " (",
                       format(round(p0, 1), decimal.mark = ",", nsmall = 1, trim = TRUE), ")"))

p_peta <- ggplot(peta_bps) +
  geom_sf(aes(fill = p0),
          colour = "white",
          linewidth = 0.4) +
  geom_text_repel(data = label_peta,
                  aes(x = x, y = y, label = teks),
                  size = 2.4, colour = "gray15",
                  segment.size = 0.2, segment.colour = "gray40",
                  min.segment.length = 0, box.padding = 0.15,
                  max.overlaps = Inf, seed = 1) +
  scale_fill_gradient(
    low = "#FFF1C1", high = "#DB8802",
    name = "Persentase Penduduk Miskin (%)") +
  labs(
    title = "Persentase Penduduk Miskin Menurut Provinsi",
    subtitle = "Data Numerik Kontinu, Maret 2025 (angka dalam kurung = persen penduduk miskin)",
    caption = "Sumber: BPS (2025); batas wilayah: GeoJSON 38 Provinsi (CC BY 4.0)") +
  tema_peta +
  theme(legend.key.width = unit(1.8, "cm"))
p_peta
ggsave("hasil_visualisasi_final/V1_choropleth_p0.png", p_peta,
       width = 15, height = 7, dpi = 300, bg = "white")

# V2. SCATTER PLOT DENGAN GARIS REGRESI (Materi 11)
p_scatter <- ggplot(dat,
                    aes(x = sanitasi,
                        y = p0)) +
  geom_point(alpha = 0.65,
             colour = "#42529B",
             size = 3) +
  geom_smooth(method = "lm",
              se = FALSE,
              colour = "#D91D62") +
  geom_text_repel(aes(label = provinsi),
                  size = 3, colour = "gray15",
                  segment.size = 0.2, segment.colour = "gray50",
                  min.segment.length = 0.1, box.padding = 0.25,
                  max.overlaps = Inf, seed = 1) +
  labs(title = "Sanitasi Layak dan Kemiskinan Antarprovinsi",
       subtitle = "Maret 2025; 38 provinsi",
       x = "Rumah tangga dengan sanitasi layak (%)",
       y = "Persentase penduduk miskin (%)",
       caption = "Sumber: BPS (2025), diolah. Garis merah: regresi linear seluruh provinsi.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = "#26336B"),
        plot.caption = element_text(colour = "gray50", hjust = 0))
p_scatter
ggsave("hasil_visualisasi_final/V2_scatter_regresi.png", p_scatter,
       width = 14, height = 9.5, dpi = 300, bg = "white")

# V3. FACETED DOT PLOT: Peringkat Provinsi pada Dua Indikator (Materi 10)
dot_long <- dat |>
  mutate(provinsi = reorder(provinsi, p0)) |>
  pivot_longer(c(p0, sanitasi), names_to = "indikator", values_to = "nilai") |>
  mutate(indikator = factor(recode(indikator,
                                   p0 = "Penduduk miskin (%)",
                                   sanitasi = "Sanitasi layak (%)"),
                            levels = c("Penduduk miskin (%)", "Sanitasi layak (%)")))

p_dot <- ggplot(dot_long, aes(x = nilai, y = provinsi, colour = indikator)) +
  geom_segment(aes(xend = 0, yend = provinsi), colour = "grey80") +
  geom_point(size = 3) +
  facet_wrap(~ indikator, nrow = 1, scales = "free_x") +
  scale_colour_manual(values = c("Penduduk miskin (%)" = "#DB8802",
                                 "Sanitasi layak (%)" = "#42529B"),
                      guide = "none") +
  scale_x_continuous(limits = c(0, NA)) +
  labs(title = "Peringkat Provinsi: Kemiskinan dan Sanitasi Layak",
       subtitle = "Maret 2025; provinsi diurutkan dari persentase penduduk miskin tertinggi (atas)",
       x = "Persentase (%)", y = NULL,
       caption = "Sumber: BPS (2025), diolah. Urutan provinsi sama pada kedua panel; skala sumbu x tiap panel berbeda.") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", colour = "#26336B"),
        plot.caption = element_text(colour = "gray50", hjust = 0),
        strip.text = element_text(face = "bold"),
        panel.grid.major.y = element_line(colour = "gray92"))
p_dot
ggsave("hasil_visualisasi_final/V3_dotplot_peringkat.png", p_dot,
       width = 11, height = 9.5, dpi = 300, bg = "white")

cat("\n== V1 / V3: P0 dan sanitasi ==\n")
print(summary(dat$p0)); print(summary(dat$sanitasi))
print(dat |> arrange(desc(p0)) |> select(provinsi, p0, sanitasi) |> head(7))
print(dat |> arrange(p0) |> select(provinsi, p0, sanitasi) |> head(3))
print(dat |> arrange(sanitasi) |> select(provinsi, p0, sanitasi) |> head(3))
print(dat |> arrange(desc(sanitasi)) |> select(provinsi, p0, sanitasi) |> head(3))

cat("\n== V2: hubungan sanitasi - P0 ==\n")
print(cor.test(dat$sanitasi, dat$p0, method = "spearman", exact = FALSE))
m_all <- lm(p0 ~ sanitasi, data = dat)
cat("Regresi semua provinsi: b =", round(coef(m_all)[2], 3),
    " R2 =", round(summary(m_all)$r.squared, 3), "\n")

cat("\nSelesai. Grafik tersimpan di folder hasil_visualisasi_final/\n")


# TAMBAHAN ANALISIS STATISTIK
# T1. Statistik deskriptif
cat("\n== T1. Statistik deskriptif ==\n")
deskriptif <- dat |>
  summarise(
    across(c(p0, sanitasi),
           list(rata2 = mean, sd = sd, median = median,
                min = min, maks = max),
           .names = "{.col}_{.fn}")
  )
print(t(deskriptif))

# T2. Uji normalitas Shapiro-Wilk (dasar pemilihan Spearman)
cat("\n== T2. Uji normalitas Shapiro-Wilk ==\n")
print(shapiro.test(dat$p0))
print(shapiro.test(dat$sanitasi))

# T3. Ringkasan regresi linear sederhana
cat("\n== T3. Ringkasan regresi linear sederhana ==\n")
print(summary(m_all))
print(confint(m_all))

# T4. Pemeriksaan asumsi regresi
cat("\n== T4. Pemeriksaan asumsi regresi ==\n")
# Normalitas residual
print(shapiro.test(resid(m_all)))
# Homoskedastisitas (Breusch-Pagan)
library(lmtest)
print(bptest(m_all))
# Pengaruh pencilan (Cook's distance; batas acuan 4/n)
dat$cooks_d <- cooks.distance(m_all)
cat("Batas acuan Cook's distance (4/n) =", round(4 / nrow(dat), 3), "\n")
print(dat |> arrange(desc(cooks_d)) |> select(provinsi, p0, sanitasi, cooks_d) |> head(5))

# T5. Analisis sensitivitas: tanpa Papua Pegunungan dan Papua Tengah
cat("\n== T5. Analisis sensitivitas (tanpa Papua Pegunungan dan Papua Tengah) ==\n")
dat_sens <- dat |> filter(!provinsi %in% c("Papua Pegunungan", "Papua Tengah"))
cat("Jumlah observasi:", nrow(dat_sens), "\n")
print(cor.test(dat_sens$sanitasi, dat_sens$p0, method = "spearman", exact = FALSE))
m_sens <- lm(p0 ~ sanitasi, data = dat_sens)
print(summary(m_sens))
print(shapiro.test(resid(m_sens)))
print(bptest(m_sens))

