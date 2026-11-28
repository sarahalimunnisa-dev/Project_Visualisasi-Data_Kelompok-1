# Project_Visualisasi-Data_Kelompok-1
Analisis Hubungan Akses Sanitasi Layak dengan Tingkat Kemiskinan di Indonesia pada Bulan Maret Tahun 2025

1. Deskripsi Singkat Proyek
Proyek ini bertujuan untuk menganalisis hubungan antara persentase rumah tangga yang memiliki akses terhadap sanitasi layak dengan persentase penduduk miskin di Indonesia pada tahun 2025. Analisis dilakukan menggunakan data sekunder yang diperoleh dari Badan Pusat Statistik (BPS) pada tingkat provinsi.
Data yang digunakan merupakan hasil penggabungan dua dataset BPS, yaitu data persentase rumah tangga yang memiliki akses terhadap sanitasi layak menurut provinsi dan klasifikasi desa serta data jumlah dan persentase penduduk miskin menurut provinsi. Data kemiskinan yang digunakan secara khusus adalah data periode Maret 2025, sedangkan data sanitasi menggunakan hasil Susenas Maret 2025 dengan kategori perkotaan dan perdesaan secara keseluruhan.
Kedua dataset digabungkan berdasarkan nama provinsi sehingga menghasilkan 38 observasi yang mewakili seluruh provinsi di Indonesia. Selanjutnya, data dianalisis menggunakan metode statistik dan divisualisasikan dengan perangkat lunak R untuk mengetahui gambaran persebaran, pola hubungan, serta keterkaitan antara akses sanitasi layak dan tingkat kemiskinan antarprovinsi.

2. Tujuan Pembangunan Berkelanjutan (SDGs) yang Dipilih
Proyek ini berkaitan dengan dua tujuan Sustainable Development Goals (SDGs), yaitu:
SDG 6 – Clean Water and Sanitation (Air Bersih dan Sanitasi Layak)

SDG 6 bertujuan untuk menjamin ketersediaan serta pengelolaan air bersih dan sanitasi yang berkelanjutan bagi semua orang. Fokus proyek ini berkaitan dengan Target 6.2, yaitu mencapai akses terhadap sanitasi dan kebersihan yang layak dan merata bagi semua pada tahun 2030.
Indikator yang digunakan adalah persentase rumah tangga yang memiliki akses terhadap sanitasi layak. Indikator ini digunakan untuk menggambarkan kondisi akses sanitasi pada setiap provinsi di Indonesia.

SDG 1 – No Poverty (Tanpa Kemiskinan)

SDG 1 bertujuan untuk mengakhiri kemiskinan dalam segala bentuk di mana pun. Proyek ini berkaitan dengan Target 1.2, yaitu mengurangi setidaknya setengah proporsi penduduk yang hidup dalam kemiskinan berdasarkan definisi nasional pada tahun 2030.
Indikator yang digunakan adalah persentase penduduk miskin menurut provinsi pada Maret 2025. Indikator ini digunakan untuk menggambarkan tingkat kemiskinan di setiap provinsi.
Dengan menggabungkan kedua indikator tersebut, proyek ini ingin melihat apakah provinsi dengan tingkat akses sanitasi layak yang lebih tinggi cenderung memiliki persentase penduduk miskin yang lebih rendah.

3. Anggota Kelompok

   Muhammad Rieva Ahyana (K1D025047)
   Hanna Allyaardana (K1D025072)
   Nisrinaya Aprilla (K1D025074)
   Muhammad Rafif Adrianto (K1D025096)
   Sarah Alimunnisa (K1D025104)

4. Struktur Repositori

Repositori GitHub disusun dengan struktur folder sebagai berikut:
project-visualisasi-data/
│
├── data/
│   ├── raw/
│   │   ├── data_sanitasi_2025.xlsx
│   │   └── data_kemiskinan_2025.xlsx
│   │
│   └── processed/
│       └── data_gabungan_2025.xlsx
│
├── R/
│   ├── 01_data_validation.R
│   ├── 02_data_cleaning_merging.R
│   ├── 03_visualisasi.R
│   └── 04_analisis_statistik.R
│
├── output/
│   ├── visualisasi/
│   └── hasil_analisis/
│
├── laporan/
│   └── laporan_proyek.pdf
│
├── poster/
│   └── poster_proyek.pdf
│
├── README.md
└── .gitignore

Keterangan struktur folder:

data/raw/: Menyimpan dataset asli yang diperoleh dari BPS sebelum dilakukan pengolahan.

data/processed/: Menyimpan dataset yang telah melalui proses pembersihan dan penggabungan.

R/: Menyimpan seluruh script R yang digunakan dalam proses validasi data, pembersihan data, visualisasi, dan analisis statistik.

output/visualisasi/: Menyimpan hasil grafik atau visualisasi data.

output/hasil_analisis/: Menyimpan hasil pengujian statistik dan output analisis.

laporan/: Menyimpan laporan akhir proyek.

poster/: Menyimpan poster hasil visualisasi data.

README.md: Berisi deskripsi proyek, tujuan SDGs, anggota kelompok, struktur repositori, sumber data, serta petunjuk menjalankan kode R.

.gitignore: Mengatur file atau folder yang tidak perlu diunggah ke repositori.

5. Petunjuk Menjalankan Kode R

Untuk menjalankan seluruh proses pengolahan dan analisis data, pengguna perlu menggunakan R atau RStudio.

A. Persiapan

Pastikan R dan RStudio telah terinstal pada perangkat.

Unduh atau clone repositori GitHub proyek.

Buka folder proyek melalui RStudio.

Pastikan seluruh file dataset berada pada folder data/ sesuai struktur repositori.

B. Instalasi dan Pemanggilan Package

Jalankan kode berikut untuk menginstal package yang diperlukan:

install.packages(c("readxl", "dplyr", "ggplot2"))

Selanjutnya, panggil package:

library(readxl)
library(dplyr)
library(ggplot2)

C. Membaca Dataset

Dataset yang telah digabungkan dapat dibaca menggunakan kode berikut:

data <- read_excel("data/processed/data_gabungan_2025.xlsx")

Periksa data yang telah dibaca:

head(data)
str(data)
summary(data)

D. Menjalankan Analisis

Jalankan script secara berurutan sesuai tahapan pengolahan data:

01_data_validation.R – Memeriksa kelengkapan, tipe data, dan konsistensi dataset.

02_data_cleaning_merging.R – Melakukan pembersihan dan penggabungan dataset.

03_visualisasi.R – Menghasilkan visualisasi untuk menggambarkan karakteristik dan pola data.

04_analisis_statistik.R – Melakukan analisis statistik untuk mengetahui hubungan antara akses sanitasi layak dan persentase penduduk miskin.

Setiap script dapat dijalankan melalui tombol Run pada RStudio atau menggunakan perintah source():

source("R/01_data_validation.R")
source("R/02_data_cleaning_merging.R")
source("R/03_visualisasi.R")
source("R/04_analisis_statistik.R")

E. Melihat Hasil

Hasil visualisasi dan analisis dapat dilihat melalui tab Plots pada RStudio atau melalui file yang tersimpan pada folder output/.

Pastikan seluruh tahapan dijalankan secara berurutan agar hasil analisis menggunakan dataset yang telah melalui proses validasi dan pengolahan.
