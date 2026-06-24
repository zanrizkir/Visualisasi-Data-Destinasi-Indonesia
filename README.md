# Visualisasi Data Destinasi Pariwisata Indonesia

Repositori ini memuat implementasi proyek visualisasi data interaktif yang berfokus pada analisis tren kunjungan destinasi wisata di Indonesia. Pengembangan proyek ini menggunakan bahasa pemrograman R untuk memetakan penyebaran geografis pengunjung, proporsi tingkat kunjungan domestik dan mancanegara, serta kalkulasi estimasi pendapatan daerah berdasarkan harga tiket destinasi.

Struktur repositori ini dibagi menjadi dua komponen utama untuk menjaga keterbacaan dan modularitas. Komponen pertama adalah proses pra-pemrosesan data yang didokumentasikan menggunakan Quarto Markdown. Proses ini melibatkan pembersihan data mentah, kalkulasi variabel baru, dan penggabungan dataset menggunakan pipeline dari library dplyr. Komponen kedua adalah skrip utama yang berisi arsitektur antarmuka pengguna dan pengaturan logika server untuk menjalankan dashboard interaktif berbasis framework Shiny.

Aplikasi dashboard yang dihasilkan memuat komponen reaktif seperti filter berdasarkan tahun dan jenis wisata. Sistem ini menyajikan informasi melalui visualisasi grafis berupa diagram batang untuk peringkat destinasi, diagram donat untuk rasio provinsi, serta peta geografis menggunakan library Leaflet untuk meninjau kepadatan pengunjung berdasarkan skala dan koordinat kota.
