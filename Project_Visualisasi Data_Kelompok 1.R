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
# V4. Lima provinsi dengan akses sanitasi layak terendah
# Urutan batang dan warna disesuaikan dengan gambar referensi.
data_sanitasi_terendah <- dat |>
  filter(!is.na(sanitasi)) |>
  arrange(sanitasi, provinsi) |>
  slice_head(n = 5) |>
  mutate(provinsi_plot = factor(provinsi, levels = rev(provinsi)))

p_v4_sanitasi_terendah <- ggplot(
  data_sanitasi_terendah,
  aes(x = sanitasi, y = provinsi_plot)
) +
  geom_col(fill = "#4166AA", width = 0.72) +
  geom_text(
    aes(label = paste0(sub("\\.?0+$", "", sprintf("%.2f", sanitasi)), "%")),
    hjust = -0.12,
    size = 3.5
  ) +
  scale_x_continuous(
    breaks = seq(0, 100, by = 25),
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    title = "5 Provinsi dengan Akses Sanitasi Layak Terendah",
    x = "Sanitasi Layak (%)",
    y = "Provinsi"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", colour = "black"),
    panel.grid.major.y = element_line(colour = "gray90"),
    panel.grid.minor = element_line(colour = "gray94")
  )

p_v4_sanitasi_terendah

ggsave(
  "hasil_visualisasi_final/V4_5_provinsi_sanitasi_terendah.png",
  p_v4_sanitasi_terendah,
  width = 10, height = 9, dpi = 300, bg = "white"
)

# V5. Lima provinsi dengan persentase penduduk miskin tertinggi
# Urutan batang dan warna disesuaikan dengan gambar referensi.
data_kemiskinan_tertinggi <- dat |>
  filter(!is.na(p0)) |>
  arrange(desc(p0), provinsi) |>
  slice_head(n = 5) |>
  mutate(provinsi_plot = factor(provinsi, levels = rev(provinsi)))

p_v5_kemiskinan_tertinggi <- ggplot(
  data_kemiskinan_tertinggi,
  aes(x = p0, y = provinsi_plot)
) +
  geom_col(fill = "#27773E", width = 0.72) +
  geom_text(
    aes(label = paste0(sub("\\.?0+$", "", sprintf("%.2f", p0)), "%")),
    hjust = -0.12,
    size = 3.5
  ) +
  scale_x_continuous(
    breaks = seq(0, 100, by = 10),
    expand = expansion(mult = c(0, 0.20))
  ) +
  labs(
    title = "5 Provinsi dengan Penduduk Miskin Tertinggi",
    x = "Penduduk Miskin (%)",
    y = "Provinsi"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", colour = "black"),
    panel.grid.major.y = element_line(colour = "gray90"),
    panel.grid.minor = element_line(colour = "gray94")
  )

p_v5_kemiskinan_tertinggi

ggsave(
  "hasil_visualisasi_final/V5_5_provinsi_kemiskinan_tertinggi.png",
  p_v5_kemiskinan_tertinggi,
  width = 10, height = 9, dpi = 300, bg = "white"
)

# V6. Peta kombinasi kemiskinan dan sanitasi tidak layak
# Sanitasi tidak layak = 100% - sanitasi layak.
# Kelas rendah, sedang, dan tinggi dibagi menjadi tiga kelompok data.
peta_bivariat_data <- peta_bps |>
  mutate(
    sanitasi_tidak_layak = 100 - sanitasi,
    kelas_kemiskinan_num = dplyr::ntile(p0, 3),
    kelas_sanitasi_num = dplyr::ntile(sanitasi_tidak_layak, 3),
    kelas_kemiskinan = factor(
      kelas_kemiskinan_num,
      levels = 1:3,
      labels = c("Rendah", "Sedang", "Tinggi")
    ),
    kelas_sanitasi = factor(
      kelas_sanitasi_num,
      levels = 1:3,
      labels = c("Rendah", "Sedang", "Tinggi")
    ),
    kombinasi = paste(
      as.character(kelas_sanitasi),
      as.character(kelas_kemiskinan),
      sep = " - "
    )
  )

# Warna diambil dari warna kotak legenda pada gambar referensi.
# Kolom = kemiskinan (Rendah-Sedang-Tinggi).
# Baris = sanitasi tidak layak (Tinggi-Sedang-Rendah).
warna_bivariat <- c(
  "Tinggi - Rendah" = "#BE6AA0",
  "Tinggi - Sedang" = "#A45A8A",
  "Tinggi - Tinggi" = "#3B4893",
  "Sedang - Rendah" = "#BDAED3",
  "Sedang - Sedang" = "#9C99C8",
  "Sedang - Tinggi" = "#6B83B4",
  "Rendah - Rendah" = "#E8E8E8",
  "Rendah - Sedang" = "#ACE5E4",
  "Rendah - Tinggi" = "#5BC8C8"
)

# Peta utama.
p_v6_peta_bivariat <- ggplot(peta_bivariat_data) +
  geom_sf(
    aes(fill = kombinasi),
    colour = "white",
    linewidth = 0.25
  ) +
  scale_fill_manual(values = warna_bivariat, drop = FALSE) +
  labs(
    title = "Kemiskinan dan Sanitasi Tidak Layak Menurut Provinsi",
    subtitle = "Indonesia, Maret 2025"
  ) +
  tema_peta +
  theme(
    legend.position = "none",
    plot.title = element_text(size = 17, face = "bold", colour = "#26336B"),
    plot.subtitle = element_text(size = 11, colour = "gray40"),
    plot.margin = margin(12, 15, 0, 15)
  )

# Legenda matriks 3 x 3 seperti gambar referensi.
legenda_bivariat_data <- tidyr::expand_grid(
  kelas_kemiskinan = factor(
    c("Rendah", "Sedang", "Tinggi"),
    levels = c("Rendah", "Sedang", "Tinggi")
  ),
  kelas_sanitasi = factor(
    c("Rendah", "Sedang", "Tinggi"),
    levels = c("Rendah", "Sedang", "Tinggi")
  )
) |>
  mutate(
    kombinasi = paste(
      as.character(kelas_sanitasi),
      as.character(kelas_kemiskinan),
      sep = " - "
    )
  )

p_v6_legenda_bivariat <- ggplot(
  legenda_bivariat_data,
  aes(x = kelas_kemiskinan, y = kelas_sanitasi, fill = kombinasi)
) +
  geom_tile(colour = "white", linewidth = 1.5, width = 0.9, height = 0.9) +
  scale_x_discrete(position = "top", drop = FALSE) +
  scale_y_discrete(
    limits = c("Rendah", "Sedang", "Tinggi"),
    drop = FALSE
  ) +
  scale_fill_manual(values = warna_bivariat, drop = FALSE) +
  coord_fixed() +
  labs(
    title = "Kombinasi Indikator",
    x = "Kemiskinan",
    y = "Sanitasi tidak layak"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5, size = 10),
    axis.title.x.top = element_text(face = "plain", size = 9, margin = margin(b = 2)),
    axis.title.x.bottom = element_blank(),
    axis.title.y = element_text(face = "plain", size = 9, margin = margin(r = 5)),
    axis.text = element_text(size = 8, colour = "gray35"),
    axis.ticks = element_blank(),
    plot.margin = margin(0, 15, 12, 15)
  )

# Menggabungkan peta dan legenda matriks menjadi SATU tampilan.
# Legenda 3 x 3 berada tepat di bawah peta, bukan ditampilkan sebagai grafik terpisah.
file_peta_bivariat <- "hasil_visualisasi_final/V6_peta_kombinasi_kemiskinan_sanitasi.png"

tampilkan_peta_bivariat <- function() {
  grid::grid.newpage()

  layout_peta_legenda <- grid::grid.layout(
    nrow = 2,
    ncol = 1,
    heights = grid::unit(c(0.72, 0.28), "null")
  )

  grid::pushViewport(grid::viewport(layout = layout_peta_legenda))

  # Bagian atas: peta Indonesia berwarna berdasarkan kombinasi dua indikator.
  grid::pushViewport(grid::viewport(layout.pos.row = 1))
  grid::grid.draw(ggplot2::ggplotGrob(p_v6_peta_bivariat))
  grid::popViewport()

  # Bagian bawah: satu legenda gabungan berbentuk matriks 3 x 3.
  # Kolom = tingkat kemiskinan; baris = tingkat sanitasi tidak layak.
  grid::pushViewport(grid::viewport(layout.pos.row = 2))
  grid::grid.draw(ggplot2::ggplotGrob(p_v6_legenda_bivariat))
  grid::popViewport()

  grid::popViewport()
}

# Simpan satu gambar utuh (peta + legenda gabungan).
png(
  filename = file_peta_bivariat,
  width = 1800,
  height = 1620,
  res = 180,
  bg = "white"
)
tampilkan_peta_bivariat()
dev.off()

# Tampilkan SATU hasil gabungan di panel Plot RStudio.
tampilkan_peta_bivariat()

cat("\nTambahan visualisasi V4, V5, dan V6 selesai.\n")


cat("\n== V1 / V3: P0 dan sanitasi ==\n")
cat("Provinsi dengan sanitasi di bawah nasional (85,37%):", sum(dat$sanitasi < sanitasi_nasional), "dari 38\n")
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

