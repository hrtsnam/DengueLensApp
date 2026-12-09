# Menerjemahkan hasil statistik menjadi kesimpulan bahasa sehari-hari
# beserta artinya untuk pencegahan. Membutuhkan: kewaspadaan.R (NAMA_BULAN),
# correlation.R (korelasi_antarperiode, korelasi_waktu)

library(tidyverse)

fmt_angka   <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
fmt_desimal <- function(x, d = 2) format(round(x, d), decimal.mark = ",", trim = TRUE)

# ---------- Naik-turun kasus (statistik deskriptif) ----------
jelaskan_deskriptif <- function(x) {
  x <- x[!is.na(x)]
  rata <- mean(x); med <- median(x); cv <- sd(x) / rata * 100
  variasi <- if (cv < 30) "relatif stabil" else if (cv < 60) "cukup berubah-ubah" else "sangat berubah-ubah"
  list(
    kesimpulan = paste0("Rata-rata ", fmt_angka(rata), " kasus per bulan, tetapi pada bulan yang biasa hanya sekitar ",
                        fmt_angka(med), " kasus (separuh bulan berada di bawah angka itu). Kasus ", variasi,
                        " dari bulan ke bulan."),
    implikasi = if (rata > 1.2 * med) {
      "Beberapa bulan lonjakan menarik rata-rata ke atas. Rencanakan kapasitas untuk bulan lonjakan, bukan untuk rata-rata."
    } else {
      "Sebaran kasus cukup seimbang, sehingga rata-rata bisa dipakai sebagai patokan perencanaan."
    }
  )
}

# ---------- Pola lonjakan (uji dispersi Poisson) ----------
jelaskan_distribusi <- function(disp) {
  bergelombang <- disp$p_value < 0.05 && disp$indeks_dispersi > 1.5
  list(
    kesimpulan = if (bergelombang) {
      "Kasus datang bergelombang: banyak bulan yang sepi, lalu sesekali melonjak sangat tinggi. Lonjakannya jauh lebih besar daripada yang terjadi bila kasus muncul acak dan merata."
    } else {
      "Kasus muncul relatif merata dari bulan ke bulan, tanpa lonjakan ekstrem."
    },
    implikasi = if (bergelombang) {
      "Siapkan sumber daya untuk skenario lonjakan, bukan untuk rata-rata. Rata-rata akan meremehkan kebutuhan saat musim tinggi."
    } else {
      "Perencanaan berdasarkan rata-rata cukup memadai."
    }
  )
}

# ---------- Hubungan antarbulan (korelasi) ----------
jelaskan_korelasi <- function(x, tanggal) {
  lag <- korelasi_antarperiode(x, 1)
  wkt <- korelasi_waktu(tanggal, x)
  rl <- lag$r[lag$metode == "Spearman"]
  rw <- wkt$r[wkt$metode == "Spearman"]
  pw <- wkt$p_value[wkt$metode == "Spearman"]

  kes_lag <- if (rl >= 0.7) {
    "Kasus bulan ini sangat dipengaruhi bulan lalu: bila bulan ini tinggi, bulan depan hampir pasti masih tinggi."
  } else if (rl >= 0.4) {
    "Kasus bulan ini cukup dipengaruhi bulan lalu: bulan tinggi cenderung disusul bulan tinggi."
  } else {
    "Kasus bulan ini hanya lemah dipengaruhi bulan lalu."
  }
  imp_lag <- if (rl >= 0.4) {
    "Begitu kasus mulai naik, tindakan perlu segera karena kenaikan cenderung berlanjut ke bulan berikutnya."
  } else {
    "Pantau tiap bulan, karena kenaikan bulan ini tidak otomatis berlanjut."
  }

  if (pw < 0.05 && rw > 0.2) {
    kes_w <- "Ada kecenderungan kasus naik dari tahun ke tahun (lemah)."
    imp_w <- "Pantau apakah beban kasus makin berat dan pertimbangkan memperkuat pengendalian jangka panjang."
  } else if (pw < 0.05 && rw < -0.2) {
    kes_w <- "Ada kecenderungan kasus turun dari tahun ke tahun (lemah)."
    imp_w <- "Pertahankan program pengendalian yang sedang berjalan."
  } else {
    kes_w <- "Tidak ada arah naik atau turun yang konsisten dari tahun ke tahun. Naik-turunnya mengikuti musim dan siklus."
    imp_w <- "Rencana per musim tetap relevan: bersiap sebelum musim tinggi setiap tahun."
  }
  list(kesimpulan = paste(kes_lag, kes_w), implikasi = paste(imp_lag, imp_w))
}

# ---------- Bandingkan dua tahun (uji hipotesis) ----------
jelaskan_uji <- function(hasil, d, a, b) {
  med <- d |> group_by(tahun) |> summarise(m = median(kasus), .groups = "drop")
  ma <- med$m[med$tahun == a]; mb <- med$m[med$tahun == b]
  sig <- isTRUE(hasil$ringkasan$signifikan)
  tinggi <- if (ma >= mb) a else b
  rendah <- if (ma >= mb) b else a
  list(
    kesimpulan = if (sig) {
      paste0("Kasus tahun ", tinggi, " memang lebih tinggi daripada tahun ", rendah, " (median bulanan ",
             fmt_angka(max(ma, mb)), " dibanding ", fmt_angka(min(ma, mb)),
             "). Perbedaan ini cukup kuat untuk dianggap nyata, bukan kebetulan.")
    } else {
      paste0("Belum cukup bukti bahwa kasus tahun ", a, " dan ", b, " berbeda (median bulanan ",
             fmt_angka(ma), " dan ", fmt_angka(mb), ").")
    },
    implikasi = if (sig) {
      "Beban kasus tiap tahun tidak sama. Jangan menjadikan satu tahun sebagai patokan, dan siapkan rencana yang cukup untuk tahun yang berat."
    } else {
      "Beban kasus kedua tahun serupa, sehingga pola tahun lalu bisa dipakai sebagai acuan."
    }
  )
}

# ---------- Bandingkan wilayah ----------
jelaskan_antar <- function(antar, hasil) {
  sig <- isTRUE(hasil$ringkasan$signifikan)
  top <- head(antar$provinsi, 3)
  list(
    kesimpulan = paste0("Rata-rata kasus bulanan paling tinggi ada di ", paste(top, collapse = ", "), ". ",
                        if (sig) "Perbedaan antarkelompok pulau cukup kuat untuk dianggap nyata."
                        else "Belum cukup bukti adanya perbedaan antarpulau."),
    implikasi = "Wilayah teratas layak mendapat perhatian lebih dulu, tetapi angka belum dibagi jumlah penduduk sehingga belum bisa dibaca sebagai tingkat risiko. Untuk prioritas bulan ini, lihat halaman Rencana Pencegahan."
  )
}

# ---------- Perkiraan kasus ----------
jelaskan_prediksi <- function(r) {
  ev <- r$evaluasi[r$evaluasi$metode == r$metode_terbaik, ]
  smape <- ev$sMAPE[1]
  keyakinan <- if (is.na(smape)) "Tidak diketahui" else if (smape < 25) "Tinggi" else if (smape < 45) "Sedang" else "Rendah"
  rm <- r$ramalan
  i <- which.max(rm$prediksi)
  list(
    keyakinan = keyakinan, smape = smape,
    puncak_bulan = paste(NAMA_BULAN[month(rm$tanggal[i])], year(rm$tanggal[i])),
    puncak_nilai = rm$prediksi[i], puncak_bawah = rm$bawah[i], puncak_atas = rm$atas[i]
  )
}

plot_perkiraan <- function(r, judul, tampil_bulan = 60) {
  ggplot() +
    geom_line(data = tail(r$data, tampil_bulan), aes(tanggal, kasus), color = "grey30") +
    geom_line(data = r$uji, aes(tanggal, prediksi, group = lipatan), color = "orange", linetype = "dashed") +
    geom_ribbon(data = r$ramalan, aes(tanggal, ymin = bawah, ymax = atas), fill = "steelblue", alpha = 0.25) +
    geom_line(data = r$ramalan, aes(tanggal, prediksi), color = "steelblue", linewidth = 1) +
    scale_y_continuous(labels = scales::label_number(big.mark = ".", decimal.mark = ",")) +
    labs(title = judul,
         subtitle = "Garis abu: kasus sebenarnya. Garis biru: perkiraan ke depan. Pita biru: rentang kemungkinan.",
         caption = "Garis oranye putus-putus: tebakan model pada masa lalu yang jawabannya sudah diketahui (untuk menguji ketepatan).",
         x = NULL, y = "Kasus per bulan") +
    theme_minimal(base_size = 15)
}
