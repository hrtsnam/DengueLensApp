# Kewaspadaan dini DBD: dari pola tahun-tahun sebelumnya menjadi
# "kapan bersiap, seberapa waspada, dan apa yang dilakukan".
# Membutuhkan: db.R (get_deret_wilayah), forecast.R (hitung_buang_akhir),
#              correlation.R (korelasi_antarperiode)

library(tidyverse)

NAMA_BULAN <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", "Juli",
                "Agustus", "September", "Oktober", "November", "Desember")

# ---------- Penyiapan data ----------

# Membuang bulan terakhir yang belum lengkap (otomatis)
buang_belum_lengkap <- function(d) {
  k <- hitung_buang_akhir(d$kasus)
  if (k > 0) head(d, -k) else d
}

# Data apa adanya: tanpa bulan belum lengkap dan tanpa bulan hasil interpolasi
get_bersih <- function(w) {
  get_deret_wilayah(w) |> buang_belum_lengkap() |> filter(!diinterpolasi)
}

geser_bulan <- function(m, k) ((m - 1 + k) %% 12) + 1

# ---------- 1. Pola musiman ----------

# Indeks musiman = rata-rata (kasus bulan itu / rata-rata kasus tahun itu)
# pada tahun yang lengkap 12 bulan. 1 = setara rata-rata tahunan.
indeks_musiman <- function(d) {
  lengkap <- d |> count(tahun) |> filter(n == 12) |> pull(tahun)
  if (length(lengkap) < 3) return(NULL)
  d |>
    filter(tahun %in% lengkap) |>
    group_by(tahun) |>
    mutate(rata_tahun = mean(kasus)) |>
    ungroup() |>
    filter(rata_tahun > 0) |>
    mutate(rasio = kasus / rata_tahun) |>
    group_by(bulan) |>
    summarise(indeks = mean(rasio), rata_kasus = mean(kasus), .groups = "drop") |>
    complete(bulan = 1:12) |>
    mutate(tahun_awal = min(lengkap), tahun_akhir = max(lengkap))
}

# Fase tiap bulan: Musim tinggi (indeks >= ambang), Persiapan (n bulan sebelum
# musim tinggi mulai), selain itu Di luar musim.
fase_musiman <- function(indeks, ambang = 1.2, bulan_persiapan = 2) {
  if (all(is.na(indeks))) return(rep(NA_character_, 12))
  tinggi <- !is.na(indeks) & indeks >= ambang
  if (!any(tinggi)) tinggi[order(indeks, decreasing = TRUE)[1:3]] <- TRUE  # cadangan
  mulai <- which(tinggi & !tinggi[geser_bulan(1:12, -1)])
  persiapan <- rep(FALSE, 12)
  for (s in mulai) for (k in seq_len(bulan_persiapan)) persiapan[geser_bulan(s, -k)] <- TRUE
  persiapan <- persiapan & !tinggi
  ifelse(tinggi, "Musim tinggi", ifelse(persiapan, "Persiapan", "Di luar musim"))
}

# Ringkasan musim tinggi utama (yang total indeksnya terbesar)
ringkas_musim <- function(fase, indeks, bulan_persiapan = 2) {
  tinggi <- fase == "Musim tinggi"
  tinggi[is.na(tinggi)] <- FALSE
  if (!any(tinggi)) return(NULL)
  mulai <- which(tinggi & !tinggi[geser_bulan(1:12, -1)])
  if (length(mulai) == 0) return(NULL)   # tinggi sepanjang tahun
  runs <- lapply(mulai, \(s) {
    m <- s
    while (length(m) < 12 && tinggi[geser_bulan(tail(m, 1), 1)]) m <- c(m, geser_bulan(tail(m, 1), 1))
    m
  })
  utama <- runs[[which.max(sapply(runs, \(r) sum(indeks[r])))]]
  s <- utama[1]; e <- tail(utama, 1)
  list(
    mulai_semua = mulai, mulai = s, akhir = e, bulan = utama,
    rentang = if (s == e) NAMA_BULAN[s] else paste(NAMA_BULAN[s], "sampai", NAMA_BULAN[e]),
    puncak = which.max(indeks), indeks_puncak = max(indeks, na.rm = TRUE),
    bulan_persiapan = bulan_persiapan
  )
}

# Awal musim tinggi terdekat dari bulan b (bulan b sendiri dihitung bila awal musim)
mulai_berikutnya <- function(musim, b) {
  musim$mulai_semua[which.min((musim$mulai_semua - b) %% 12)]
}

# Bulan pertama masa persiapan untuk musim yang mulai di bulan `mulai`
awal_persiapan <- function(mulai, bulan_persiapan = 2) geser_bulan(mulai, -bulan_persiapan)

# ---------- 2. Status kasus terakhir ----------

# Membandingkan kasus bulan terakhir dengan bulan yang sama di tahun-tahun sebelumnya.
# Siaga: lebih tinggi dari >= 85% bulan pembanding; Waspada: >= 50%; selain itu Normal.
status_kasus <- function(d) {
  n <- nrow(d)
  if (n < 2) return(NULL)
  now <- d[n, ]
  banding <- d |> filter(bulan == now$bulan, tahun < now$tahun)
  m <- nrow(banding)
  lebih <- sum(banding$kasus < now$kasus)
  prop <- if (m >= 3) lebih / m else NA_real_
  status <- if (is.na(prop)) "Belum cukup data"
            else if (prop >= 0.85) "Siaga"
            else if (prop >= 0.5) "Waspada"
            else "Normal"
  berurutan <- as.integer(interval(d$tanggal[n - 1], d$tanggal[n]) %/% months(1)) == 1L
  perubahan <- if (berurutan && d$kasus[n - 1] > 0) (now$kasus - d$kasus[n - 1]) / d$kasus[n - 1] * 100 else NA_real_
  arah <- if (is.na(perubahan)) "tidak diketahui"
          else if (perubahan > 10) "naik"
          else if (perubahan < -10) "turun"
          else "stabil"
  list(status = status, tanggal = now$tanggal, kasus = now$kasus,
       n_lebih = lebih, n_banding = m, perubahan = perubahan, arah = arah)
}

keterangan_status <- function(status) {
  switch(status,
    "Normal" = "Kasus masih dalam kisaran biasa untuk bulan ini.",
    "Waspada" = "Kasus lebih tinggi dari kebanyakan bulan yang sama di tahun-tahun lalu.",
    "Siaga" = "Kasus termasuk yang tertinggi untuk bulan ini dibanding tahun-tahun lalu.",
    "Data tahun-tahun sebelumnya belum cukup untuk membandingkan.")
}

# ---------- 3. Gabungan per wilayah ----------

analisis_kewaspadaan <- function(d_interp, d_bersih, bulan_persiapan = 2, ambang = 1.2) {
  idx <- indeks_musiman(d_interp)
  if (is.null(idx)) return(NULL)
  idx$fase <- fase_musiman(idx$indeks, ambang, bulan_persiapan)
  musim <- ringkas_musim(idx$fase, idx$indeks, bulan_persiapan)
  if (!is.null(musim)) musim$periode <- paste0(idx$tahun_awal[1], " sampai ", idx$tahun_akhir[1])
  list(indeks = idx, musim = musim, status = status_kasus(d_bersih),
       bulan_persiapan = bulan_persiapan, ambang = ambang)
}

kewaspadaan_wilayah <- function(w, bulan_persiapan = 2, ambang = 1.2) {
  d <- get_deret_wilayah(w) |> buang_belum_lengkap()
  hasil <- analisis_kewaspadaan(d, filter(d, !diinterpolasi), bulan_persiapan, ambang)
  if (is.null(hasil)) return(NULL)
  hasil$r_lag <- tryCatch(korelasi_antarperiode(d$kasus, 1)$r[1], error = \(e) NA_real_)
  hasil$wilayah <- w
  hasil
}

# ---------- 4. Rekomendasi: apa, kapan, dasar analisis ----------
# Usulan berbasis pola historis dan pedoman umum pengendalian DBD.
# Cocokkan dengan pedoman Kemenkes / dinas kesehatan setempat.

rekomendasi <- function(fase, st, musim, bulan_acuan, r_lag = NA_real_) {
  baris <- function(tindakan, kapan, dasar) {
    tibble(Tindakan = tindakan, Kapan = kapan, `Dasar analisis` = dasar)
  }
  fmt1 <- \(x) format(round(x, 1), decimal.mark = ",")
  if (is.na(fase)) fase <- "Di luar musim"

  nxt <- if (is.null(musim)) NA_integer_ else mulai_berikutnya(musim, bulan_acuan)
  nama_mulai <- if (is.na(nxt)) "musim tinggi berikutnya" else NAMA_BULAN[nxt]

  dasar_pola <- if (is.null(musim)) {
    "Pola musim yang jelas belum terlihat pada data wilayah ini."
  } else {
    paste0("Pola ", musim$periode, ": musim tinggi ", musim$rentang, ", puncak ", NAMA_BULAN[musim$puncak],
           " (sekitar ", fmt1(musim$indeks_puncak), " kali rata-rata tahunan).")
  }
  dasar_lag <- if (is.na(r_lag)) {
    dasar_pola
  } else {
    kuat <- if (r_lag >= 0.7) "kuat" else if (r_lag >= 0.4) "sedang" else "lemah"
    paste0("Hubungan kasus dengan bulan sebelumnya ", kuat, " (r = ",
           format(round(r_lag, 2), decimal.mark = ","), "), sehingga kenaikan cenderung berlanjut.")
  }

  inti <- switch(fase,
    "Persiapan" = bind_rows(
      baris("Gerakkan PSN 3M Plus (menguras, menutup, mendaur ulang, plus mencegah gigitan nyamuk) di rumah, sekolah, dan tempat umum",
            "Mulai sekarang, lalu seminggu sekali",
            paste0("Kasus biasanya mulai naik pada ", nama_mulai, "; PSN mengurangi tempat jentik sebelum itu. ", dasar_pola)),
      baris("Aktifkan jumantik (1 rumah 1 jumantik) dan kader di tiap lingkungan",
            paste0("Sebelum ", nama_mulai), dasar_pola),
      baris("Cek kesiapan logistik (larvasida, bahan penyuluhan, formulir pelaporan) dan alur rujukan",
            "Dalam 2 minggu ke depan",
            "Persiapan yang selesai sebelum kasus naik membuat respons lebih cepat."),
      baris("Edukasi warga: demam tinggi mendadak 2 sampai 7 hari perlu segera diperiksa ke fasilitas kesehatan",
            "Sebelum musim tinggi, lalu terus berlanjut", dasar_pola)
    ),
    "Musim tinggi" = bind_rows(
      baris("Lanjutkan PSN 3M Plus dan kunjungan jumantik",
            "Seminggu sekali selama musim tinggi", dasar_pola),
      baris("Perkuat pemantauan dan pelaporan kasus dari puskesmas dan rumah sakit",
            "Setiap minggu", dasar_lag),
      baris("Ingatkan tanda bahaya: demam tinggi disertai nyeri perut hebat, muntah terus-menerus, perdarahan, atau sangat lemas harus segera ke fasilitas kesehatan",
            "Sepanjang musim tinggi", dasar_pola)
    ),
    bind_rows(   # Di luar musim
      baris("Lanjutkan PSN rutin di rumah dan lingkungan",
            "Seminggu sekali sepanjang tahun",
            "Menjaga tempat berkembang biak nyamuk tetap terkendali sebelum musim tinggi."),
      baris("Tinjau lokasi yang banyak kasus pada musim lalu dan perbaiki kekurangan pengendaliannya",
            "Selama masa tenang", dasar_pola),
      baris(paste0("Mulai bersiap pada ",
                   if (is.na(nxt)) "waktu yang ditentukan" else NAMA_BULAN[awal_persiapan(nxt, musim$bulan_persiapan)]),
            if (is.na(nxt)) "-" else paste0((awal_persiapan(nxt, musim$bulan_persiapan) - bulan_acuan) %% 12, " bulan lagi"),
            dasar_pola)
    )
  )

  tambahan <- tibble()
  if (!is.null(st) && st$status %in% c("Waspada", "Siaga")) {
    dasar_st <- paste0("Kasus ", format(st$tanggal, "%Y-%m"), " lebih tinggi dari ", st$n_lebih, " dari ",
                       st$n_banding, " bulan ", NAMA_BULAN[month(st$tanggal)], " sebelumnya.")
    tambahan <- bind_rows(tambahan,
      baris("Lakukan penyelidikan epidemiologi pada kasus baru dan gerakkan jumantik di sekitar rumah kasus",
            "Segera setelah ada laporan kasus baru", dasar_st))
  }
  if (!is.null(st) && st$status == "Siaga") {
    dasar_st <- paste0("Kasus ", format(st$tanggal, "%Y-%m"), " termasuk yang tertinggi untuk bulan ",
                       NAMA_BULAN[month(st$tanggal)], " (lebih tinggi dari ", st$n_lebih, " dari ", st$n_banding, " tahun pembanding).")
    tambahan <- bind_rows(tambahan,
      baris("Koordinasi lintas sektor (dinas kesehatan, puskesmas, rumah sakit, kelurahan/desa)", "Segera", dasar_st),
      baris("Pastikan kesiapan layanan (tempat tidur, cairan infus, tenaga) dan alur rujukan", "Segera", dasar_st),
      baris("Sampaikan informasi risiko dan langkah pencegahan kepada masyarakat", "Segera", dasar_st),
      baris("Pengasapan (fogging) fokus hanya bila hasil penyelidikan epidemiologi memenuhi kriteria. Bukan tindakan rutin",
            "Hanya atas hasil penyelidikan epidemiologi", "Pengasapan tidak menggantikan PSN 3M Plus.")
    )
  }
  bind_rows(tambahan, inti)
}

# ---------- 5. Prioritas antarprovinsi ----------

tabel_prioritas <- function(kw, bulan) {
  baris <- imap(kw, \(x, w) {
    if (is.null(x) || w == "Nasional") return(NULL)
    f <- coalesce(x$indeks$fase[bulan], "-")
    s <- x$status$status %||% "Belum cukup data"
    mulai_bersiap <- if (is.null(x$musim)) "-" else
      NAMA_BULAN[awal_persiapan(mulai_berikutnya(x$musim, bulan), x$musim$bulan_persiapan)]
    tibble(
      Provinsi = w, `Fase bulan ini` = f, `Status kasus terakhir` = s,
      `Data terakhir` = if (is.null(x$status)) "-" else format(x$status$tanggal, "%Y-%m"),
      `Mulai bersiap` = mulai_bersiap,
      skor = coalesce(unname(c(Siaga = 3, Waspada = 2, Normal = 1)[s]), 0) * 10 +
             coalesce(unname(c("Musim tinggi" = 2, "Persiapan" = 1)[f]), 0)
    )
  })
  list_rbind(baris) |> arrange(desc(skor), Provinsi) |> select(-skor)
}
