library(shiny)
library(bslib)
library(plotly)
library(DT)
library(leaflet)

for (f in c("db", "descriptive", "distribution", "correlation", "hypothesis",
            "forecast", "kewaspadaan", "penjelasan", "ekspor"))
  source(file.path("R", paste0(f, ".R")))

# ---------- Data dan konstanta ----------
prov_ref   <- baca_tabel("provinsi_ref")
kasus_prov <- baca_tabel("kasus_provinsi")
kasus_nas  <- baca_tabel("kasus_nasional")
meta       <- baca_tabel("metadata")

akhir_nol <- kasus_prov |>
  arrange(provinsi, tanggal) |>
  group_by(provinsi) |>
  summarise(nol = sum(tail(kasus, 3)) == 0, .groups = "drop") |>
  filter(nol) |> pull(provinsi)

pilihan_semua    <- c("Nasional", sort(prov_ref$provinsi))
pilihan_prediksi <- c("Nasional",
                      sort(setdiff(prov_ref$provinsi[prov_ref$cukup_untuk_prediksi], akhir_nol)))

CACHE_FILE <- "data/clean/cache_prediksi.rds"
cache_prediksi <- if (file.exists(CACHE_FILE)) readRDS(CACHE_FILE) else list()

# Kalender musim dan status kewaspadaan semua wilayah (dihitung sekali saat aplikasi dibuka)
BULAN_PERSIAPAN <- 2    # masa persiapan: 2 bulan sebelum musim tinggi
AMBANG_MUSIM    <- 1.2  # bulan dengan indeks musiman >= 1,2 disebut musim tinggi
kw_semua <- map(set_names(pilihan_prediksi),
                \(w) tryCatch(kewaspadaan_wilayah(w, BULAN_PERSIAPAN, AMBANG_MUSIM), error = \(e) NULL))

prov_kw <- kw_semua[setdiff(names(kw_semua), "Nasional")]
prov_kw <- prov_kw[!map_lgl(prov_kw, is.null)]
urut_prov <- prov_ref |> filter(provinsi %in% names(prov_kw)) |> arrange(pulau, provinsi) |> pull(provinsi)
mat_heat <- do.call(rbind, map(prov_kw[urut_prov], \(k) k$indeks$indeks))
rownames(mat_heat) <- urut_prov

# Skala warna peta musim (5 tingkat): rendah, di bawah rata-rata, normal, musim tinggi, sangat tinggi
skala_heat <- local({
  z <- c(0, .3, .3, .45, .45, .6, .6, .8, .8, 1)
  w <- c("#F3F4F6", "#F3F4F6", "#CFE0FF", "#CFE0FF", "#3E6FA8", "#3E6FA8",
         "#FF7A00", "#FF7A00", "#B42318", "#B42318")
  lapply(seq_along(z), \(i) list(z[i], w[i]))
})

b_now <- month(Sys.Date())

data_pratinjau <- bind_rows(mutate(kasus_nas, provinsi = "Nasional"), kasus_prov) |>
  transmute(Wilayah = provinsi, Bulan = format(tanggal, "%Y-%m"), Tahun = tahun, Kasus = kasus) |>
  arrange(Wilayah, Bulan)

bln <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun", "Jul", "Agu", "Sep", "Okt", "Nov", "Des")
fmt <- fmt_angka

aman <- function(expr) {
  tryCatch(expr, error = function(e) validate(paste("Tidak dapat dihitung:", conditionMessage(e))))
}

# ---------- Fungsi bantu tampilan ----------
kotak <- function(k) {
  div(class = "kotak-info",
      p(strong("Kesimpulan: "), k$kesimpulan),
      p(strong("Artinya untuk pencegahan: "), k$implikasi))
}

tema_status <- function(s) {
  t <- c(Siaga = "danger", Waspada = "warning", Normal = "success")[s]
  if (is.na(t)) "secondary" else unname(t)
}
tema_fase <- function(f) {
  t <- c("Musim tinggi" = "danger", "Persiapan" = "warning", "Di luar musim" = "success")[f]
  if (is.na(t)) "secondary" else unname(t)
}
jenis_fase <- function(f) {
  j <- unname(c("Musim tinggi" = "merah", "Persiapan" = "oranye", "Di luar musim" = "hijau")[f])
  ifelse(is.na(j), "abu", j)
}
jenis_status <- function(s) {
  j <- unname(c(Siaga = "merah", Waspada = "oranye", Normal = "hijau")[s])
  ifelse(is.na(j), "abu", j)
}
badge        <- function(teks, jenis) as.character(span(class = paste0("bdg bdg-", jenis), teks))
badge_fase   <- function(f) map_chr(f, \(x) badge(x, jenis_fase(x)))
badge_status <- function(s) map_chr(s, \(x) badge(x, jenis_status(x)))

sub_status <- function(st) {
  if (is.null(st)) return("-")
  paste0(NAMA_BULAN[month(st$tanggal)], " ", year(st$tanggal), ": ", fmt(st$kasus), " kasus",
         if (st$arah %in% c("naik", "turun", "stabil")) paste0(" (", st$arah, " dibanding bulan lalu)") else "")
}

fmt_bulan_str <- function(x) {
  ifelse(grepl("^[0-9]{4}-[0-9]{2}$", x), paste(bln[as.integer(substr(x, 6, 7))], substr(x, 1, 4)), x)
}

pisah_kalimat <- function(teks) {
  i <- regexpr("\\. ", teks)
  if (i < 0) list(tebal = teks, biasa = "")
  else list(tebal = substr(teks, 1, i), biasa = substr(teks, i + 2, nchar(teks)))
}

side_head <- function(judul, tag) {
  div(class = "side-head",
      span(class = "side-judul", icon("sliders"), judul),
      span(class = "mono side-tag", tag))
}
lbl_slider <- function(teks, id_nilai) {
  div(class = "lbl-baris", span(teks), textOutput(id_nilai, inline = TRUE))
}
leg_kotak <- function(warna, label) {
  span(class = "leg", span(class = "leg-kotak", style = paste0("background:", warna)), label)
}
leg_garis <- function(label) span(class = "leg", span(class = "leg-garis"), label)

panel <- function(judul, ..., sub = NULL, legenda = NULL, aksi = NULL) {
  div(class = "panel",
      div(class = "panel-head",
          div(div(class = "panel-judul", judul), if (!is.null(sub)) div(class = "panel-sub", sub)),
          div(class = "panel-aksi", legenda, aksi)),
      div(class = "panel-body", ...))
}

stat_card <- function(judul, nilai, sub = NULL, ikon_nama = NULL, badge_teks = NULL, tema = NULL) {
  numerik <- grepl("^[0-9.,]+$", nilai)
  div(class = paste("stat-card", if (!is.null(tema)) paste0("tema-", tema)),
      div(class = "stat-top", span(class = "stat-judul", judul),
          if (!is.null(ikon_nama)) span(class = "stat-ikon", icon(ikon_nama))),
      div(class = "stat-nilai-baris",
          span(class = paste("stat-nilai", if (numerik) "mono"), nilai),
          if (!is.null(badge_teks)) span(class = "stat-badge", badge_teks)),
      if (!is.null(sub)) div(class = "stat-sub", sub))
}
stat_grid <- function(..., tiga = FALSE) div(class = paste("stat-grid", if (tiga) "tiga"), ...)

banner <- function(ikon_nama, teks) {
  k <- pisah_kalimat(teks)
  div(class = "banner banner-biru",
      span(class = "banner-ikon", icon(ikon_nama)),
      div(strong(k$tebal), " ", k$biasa))
}
peringatan <- function(judul, teks) {
  div(class = "peringatan", span(class = "peringatan-ikon", icon("circle-exclamation")),
      div(strong(judul), " ", teks))
}

tabel_html <- function(df, html_cols = character(), mono_cols = character(), baris_kelas = NULL) {
  if (nrow(df) == 0) return(div(class = "catatan-kecil", "Tidak ada data."))
  kepala <- tags$tr(lapply(names(df), \(n) tags$th(n)))
  isi <- lapply(seq_len(nrow(df)), \(i) {
    tags$tr(class = if (is.null(baris_kelas)) NULL else baris_kelas[i],
            lapply(names(df), \(n) {
              v <- as.character(df[[n]][i])
              tags$td(class = if (n %in% mono_cols) "mono" else NULL,
                      if (n %in% html_cols) HTML(v) else v)
            }))
  })
  div(class = "tbl-wrap", tags$table(class = "tbl", tags$thead(kepala), tags$tbody(isi)))
}

kartu_ikon <- function(ikon_nama, warna, judul, isi) {
  div(class = "panel kartu-ikon",
      div(class = paste("ikon-kotak", warna), icon(ikon_nama)),
      div(class = "kartu-ikon-judul", judul), p(isi))
}

tema_plot <- function(p) {
  p |>
    layout(font = list(family = "Inter, system-ui, sans-serif", size = 12, color = "#3A4352"),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           margin = list(l = 50, r = 10, t = 10, b = 40),
           xaxis = list(showgrid = FALSE, zeroline = FALSE),
           yaxis = list(gridcolor = "#EEF0F3", zeroline = FALSE)) |>
    config(displayModeBar = FALSE)
}

# Grafik perkiraan interaktif: data aktual, tebakan masa lalu (uji mundur), perkiraan, dan rentang
plotly_perkiraan <- function(r, tampil_bulan = 60) {
  a <- tail(r$data, tampil_bulan)
  f <- r$ramalan |>
    mutate(teks = paste0(NAMA_BULAN[month(tanggal)], " ", year(tanggal), ": ", fmt(prediksi),
                         " kasus (", fmt(bawah), " sampai ", fmt(atas), ")"))
  sambung <- bind_rows(tibble(tanggal = tail(a$tanggal, 1), prediksi = tail(a$kasus, 1), teks = NA_character_),
                       select(f, tanggal, prediksi, teks))
  puncak <- f[which.max(f$prediksi), ]
  plot_ly() |>
    add_lines(data = r$uji, x = ~tanggal, y = ~prediksi, split = ~factor(lipatan),
              line = list(color = "rgba(255,122,0,.35)", width = 1.5, dash = "dot"),
              hoverinfo = "skip", showlegend = FALSE, inherit = FALSE) |>
    add_ribbons(data = f, x = ~tanggal, ymin = ~bawah, ymax = ~atas,
                fillcolor = "rgba(255,122,0,.16)", line = list(color = "transparent"),
                hoverinfo = "skip", showlegend = FALSE, inherit = FALSE) |>
    add_lines(data = a, x = ~tanggal, y = ~kasus, line = list(color = "#00529B", width = 2.5),
              hovertemplate = "%{x|%b %Y}: %{y:,.0f} kasus<extra></extra>", showlegend = FALSE, inherit = FALSE) |>
    add_lines(data = sambung, x = ~tanggal, y = ~prediksi, line = list(color = "#FF7A00", width = 2.5, dash = "dash"),
              text = ~teks, hoverinfo = "text", showlegend = FALSE, inherit = FALSE) |>
    add_markers(data = tail(a, 1), x = ~tanggal, y = ~kasus, marker = list(color = "#00529B", size = 9),
                hoverinfo = "skip", showlegend = FALSE, inherit = FALSE) |>
    add_markers(data = puncak, x = ~tanggal, y = ~prediksi, marker = list(color = "#FF7A00", size = 10),
                text = ~teks, hoverinfo = "text", showlegend = FALSE, inherit = FALSE) |>
    tema_plot() |>
    layout(xaxis = list(title = ""), yaxis = list(title = "Kasus per bulan"))
}

# ---------- UI ----------
tema_app <- bs_theme(
  version = 5, primary = "#00529B", secondary = "#5B6575", success = "#1E7A4C",
  warning = "#FF6B00", danger = "#B42318", info = "#2F6DB5",
  base_font = c("Inter", "system-ui", "-apple-system", "Segoe UI", "sans-serif"),
  heading_font = c("Space Grotesk", "Inter", "system-ui", "sans-serif"),
  code_font = c("JetBrains Mono", "ui-monospace", "Menlo", "Consolas", "monospace"),
  "font-size-base" = "0.92rem"
)

ui <- page_navbar(
  title = tags$span(class = "d-flex align-items-center gap-2",
                    tags$img(src = "logo.png", alt = "Logo DengueLens", height = 40, style = "display:block;"),
                    "DengueLens",
                    span(class = "brand-tahun", "2015–2024")),
  window_title = "DengueLens",
  id = "nav",
  fillable = FALSE,
  theme = tema_app,
  header = tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=JetBrains+Mono:wght@400;500;700&family=Space+Grotesk:wght@500;600;700&display=swap"),
    tags$link(rel = "stylesheet", href = "dengue.css"),
    tags$link(rel = "icon", type = "image/png", href = "favicon.png")
  ),
  nav_spacer(),
  
  # ===== Beranda =====
  nav_panel("Beranda",
            div(class = "hero",
                div(
                  span(class = "hero-pill", span(class = "dot"), "Perencanaan Pencegahan DBD Berbasis Data"),
                  h1("Tahu kapan harus bersiap, sebelum kasus naik."),
                  p("DengueLens membantu petugas kesehatan masyarakat (dinas kesehatan, puskesmas, dan kader jumantik)
           merencanakan pencegahan DBD lebih dini dengan membaca pola kasus DBD historis tahun 2015 sampai 2024."),
                  div(class = "hero-aksi",
                      actionButton("mulai", tagList(icon("calendar-check"), "Lihat Rencana Pencegahan"), class = "btn-orange"),
                      actionButton("mulai2", tagList(icon("chart-line"), "Buka Dashboard"), class = "btn-putih"))
                ),
                uiOutput("hero_ringkasan")
            ),
            div(class = "seksi-judul",
                h2("Tiga jawaban praktis dari data historis"),
                span(class = "mono seksi-tag", paste0(nrow(prov_ref), " Provinsi · Bulanan"))),
            div(class = "grid-3",
                kartu_ikon("calendar", "oranye", "Kapan harus bersiap?",
                           "Kalender musim: bulan persiapan, bulan musim tinggi, dan masa aman untuk tiap provinsi."),
                kartu_ikon("location-dot", "biru", "Di mana prioritasnya?",
                           "Peringkat provinsi menurut fase musim dan status kasus terakhir."),
                kartu_ikon("list-check", "biru", "Apa yang perlu dilakukan?",
                           "Daftar tindakan beserta waktunya, lengkap dengan alasan dari data.")
            ),
            
            # --- Bagian Peta Pantauan & Titik Kasus DBD ---
            div(
              class = "card",
              style = "background: #ffffff; border-radius: 14px; padding: 20px; margin-top: 20px; margin-bottom: 20px; box-shadow: 0 2px 8px rgba(0,0,0,0.06);",
              
              # Header Peta
              div(
                style = "display: flex; align-items: center; gap: 10px; margin-bottom: 4px; flex-wrap: wrap;",
                h3("Peta Pantauan & Titik Kasus DBD (Indonesia)", style = "margin: 0; font-weight: 700; color: #1e293b;"),
                span("● Data Historis Terkini", style = "background: #dcfce7; color: #15803d; font-size: 12px; font-weight: 600; padding: 3px 10px; border-radius: 999px;")
              ),
              p("Distribusi titik kasus, klaster kerawanan, dan laporan terkini dari fasilitas kesehatan di seluruh Indonesia", style = "color: #64748b; margin-bottom: 16px;"),
              
              # Layout 2 Kolom: Peta Kiri (8) + Panel Metrik Kanan (4)
              fluidRow(
                column(
                  width = 8,
                  leafletOutput("peta_dbd_beranda", height = "380px")
                ),
                column(
                  width = 4,
                  div(
                    style = "background: #f8fafc; border: 1px solid #e2e8f0; border-radius: 12px; padding: 16px; height: 380px; display: flex; flex-direction: column; justify-content: space-between;",
                    div(
                      h4("Sistem Pantauan & Metrik", style = "margin-top: 0; font-weight: 700; font-size: 16px; color: #0f172a;"),
                      
                      div(
                        style = "margin-bottom: 12px;",
                        span("Total Titik Terpantau", style = "font-size: 12px; color: #64748b; display: block;"),
                        textOutput("total_titik_dbd", inline = TRUE) |> tagAppendAttributes(style = "font-size: 22px; font-weight: 700; color: #0f172a;")
                      ),
                      
                      div(
                        style = "margin-bottom: 12px;",
                        span("Klaster Aktif Terbanyak", style = "font-size: 12px; color: #64748b; display: block;"),
                        textOutput("klaster_terbanyak_dbd", inline = TRUE) |> tagAppendAttributes(style = "font-size: 13px; font-weight: 700; color: #1e293b;")
                      ),
                      
                      div(
                        style = "margin-bottom: 14px;",
                        span("● Status Sistem: Pemantauan Aktif", style = "background: #dcfce7; color: #15803d; font-size: 11px; font-weight: 600; padding: 4px 8px; border-radius: 6px;")
                      ),
                      
                      selectInput(
                        "filter_prov_peta",
                        "Pilih Provinsi:",
                        choices = c("Semua Provinsi", "Jawa Barat", "DKI Jakarta", "Jawa Timur", "Sumatera Utara", "Kalimantan Timur", "Sulawesi Selatan", "Bali"),
                        selected = "Semua Provinsi",
                        width = "100%"
                      ),
                      
                      radioButtons(
                        "filter_hari_peta",
                        "Rentang Waktu:",
                        choices = c("1 Bulan Terakhir" = 1, "3 Bulan Terakhir" = 3),
                        selected = 1,
                        inline = TRUE
                      )
                    )
                  )
                )
              )
            )
            ,
            div(class = "panel", style = "margin-top:1rem",
                div(class = "panel-judul", icon("circle-info"), " Catatan penting"),
                div(class = "grid-3",
                    div(class = "catatan-kotak", "Rekomendasi berasal dari pola historis dan pedoman umum pengendalian DBD.
            DengueLens bukan sistem peringatan wabah resmi dan bukan alat diagnosis."),
                    div(class = "catatan-kotak", "Data yang tersedia sampai 2024 dan berada di tingkat provinsi
            (belum ada data kabupaten/kota)."),
                    div(class = "catatan-kotak", "Cocokkan tindakan dengan pedoman Kemenkes dan dinas kesehatan setempat.")
                )
            )
  ),
  
  # ===== Dashboard =====
  nav_panel("Dashboard",
            layout_sidebar(
              fillable = FALSE,
              sidebar = sidebar(width = 270,
                                side_head("Filter Data", "Admin1"),
                                selectInput("wil", "Wilayah", pilihan_semua, selected = "Nasional"),
                                sliderInput("thn", lbl_slider("Rentang tahun", "lbl_thn"), min = 2015, max = 2024,
                                            value = c(2015, 2024), sep = "", ticks = FALSE),
                                div(class = "catatan-samping",
                                    "Pilihan ini mengatur kartu, grafik kasus per tahun, tren, dan pola musiman.
             Daftar provinsi perhatian dan peta musim selalu menampilkan seluruh provinsi."),
                                div(class = "legenda-samping", div(class = "legenda-judul", "Legenda Status"),
                                    HTML(badge("Siaga", "merah")), HTML(badge("Waspada", "oranye")), HTML(badge("Normal", "hijau")))
              ),
              uiOutput("headline_dash"),
              uiOutput("kartu"),
              div(class = "grid-2",
                  panel("Kasus per tahun", sub = textOutput("sub_tahunan", inline = TRUE),
                        legenda = tagList(leg_kotak("#00529B", "12 bln"), leg_kotak("#C4C7CC", "< 12 bln")),
                        plotlyOutput("tahunan", height = 300)),
                  panel("Provinsi yang perlu perhatian bulan ini",
                        uiOutput("perhatian"),
                        p(class = "catatan-kecil", "Urutan menurut fase musim bulan ini dan status kasus terakhir.
                 Lihat halaman Rencana Pencegahan untuk tindakannya."))
              ),
              div(class = "grid-2",
                  panel("Tren kasus bulanan", sub = textOutput("sub_tren", inline = TRUE),
                        plotlyOutput("tren", height = 300)),
                  panel("Pola musiman: rata-rata kasus per bulan kalender", sub = "Puncak musiman ditandai oranye",
                        plotlyOutput("musiman", height = 300))
              ),
              panel("Peta musim: kapan tiap provinsi biasanya naik",
                    sub = "Makin gelap warnanya, makin tinggi kasus pada bulan itu dibanding rata-rata tahunan provinsi
                   tersebut (rata-rata 2015 sampai 2023). Provinsi dikelompokkan menurut pulau.",
                    legenda = span(class = "leg", "Rendah",
                                   leg_kotak("#F3F4F6", ""), leg_kotak("#CFE0FF", ""), leg_kotak("#3E6FA8", ""),
                                   leg_kotak("#FF7A00", ""), leg_kotak("#B42318", ""), "Tinggi"),
                    plotlyOutput("heat", height = 780))
            )
  ),
  
  # ===== Rencana Pencegahan =====
  nav_panel("Rencana Pencegahan",
            layout_sidebar(
              fillable = FALSE,
              sidebar = sidebar(width = 270,
                                side_head("Filter Rencana", "Musim"),
                                selectInput("wil_r", "Wilayah", pilihan_prediksi, selected = "Nasional"),
                                selectInput("bulan_r", "Bulan yang ingin dilihat", choices = setNames(1:12, NAMA_BULAN),
                                            selected = as.character(b_now)),
                                div(class = "catatan-samping", "Bawaan: bulan saat ini. Ubah untuk merencanakan bulan lain."),
                                div(class = "legenda-samping", div(class = "legenda-judul", "Legenda Kalender Musim"),
                                    HTML(badge("Musim tinggi", "merah")), HTML(badge("Persiapan", "oranye")),
                                    HTML(badge("Di luar musim", "hijau")))
              ),
              uiOutput("headline_r"),
              uiOutput("kartu_r"),
              uiOutput("peringatan_data_r"),
              panel("Kalender musim DBD", sub = textOutput("sub_kalender", inline = TRUE),
                    legenda = tagList(leg_kotak("#B42318", "Musim tinggi"), leg_kotak("#FF7A00", "Persiapan"),
                                      leg_kotak("#1E7A4C", "Di luar musim")),
                    plotlyOutput("kalender_r", height = 330),
                    p(class = "catatan-kecil", "Batang menunjukkan seberapa tinggi kasus pada bulan itu dibanding rata-rata
               satu tahun (1 = sama dengan rata-rata). Batang berbingkai hitam adalah bulan yang dipilih.")),
              panel("Yang perlu dilakukan", sub = textOutput("sub_aksi", inline = TRUE),
                    aksi = downloadButton("unduh_rencana", "Unduh rencana (Excel)", class = "btn-unduh",
                                          icon = icon("file-excel")),
                    uiOutput("aksi_r"),
                    p(class = "catatan-kecil", "Usulan berdasarkan pola historis dan pedoman umum pengendalian DBD,
               bukan instruksi resmi. Cocokkan dengan pedoman Kemenkes dan dinas kesehatan setempat.")),
              panel("Prioritas provinsi pada bulan terpilih", sub = textOutput("sub_prioritas", inline = TRUE),
                    aksi = downloadButton("unduh_prioritas", "Unduh prioritas provinsi (Excel)", class = "btn-unduh",
                                          icon = icon("file-excel")),
                    uiOutput("prioritas_r"),
                    p(class = "catatan-kecil", "Diurutkan dari yang paling perlu perhatian. Status kasus mengikuti data
               terakhir tiap provinsi (lihat kolom Data terakhir), sedangkan fase mengikuti bulan yang dipilih.")),
              accordion(open = FALSE,
                        accordion_panel("Lihat detail statistik",
                                        uiOutput("detail_r"),
                                        p(class = "catatan-kecil", "Indeks musiman = rata-rata dari (kasus bulan itu dibagi rata-rata kasus tahun
             itu) pada tahun yang lengkap 12 bulan. Bulan dengan indeks 1,2 atau lebih disebut musim tinggi.
             Masa persiapan adalah 2 bulan sebelum musim tinggi mulai. Status kasus membandingkan bulan terakhir
             dengan bulan yang sama di tahun-tahun sebelumnya: Siaga bila lebih tinggi dari 85% atau lebih bulan
             pembanding, Waspada bila 50% atau lebih, selain itu Normal."))
              ),
              panel("Panduan untuk warga", sub = NULL,
                    div(class = "grid-3 panduan-grid",
                        div(class = "catatan-kotak", "Seminggu sekali: kuras bak mandi dan tempat penampungan air, tutup rapat
              tempat air, dan daur ulang atau singkirkan barang bekas yang bisa menampung air (3M)."),
                        div(class = "catatan-kotak", "Tambahan (plus): pasang kasa jendela, pakai lotion antinyamuk, dan hindari
              menggantung pakaian di dalam rumah."),
                        div(class = "catatan-kotak", "Bila demam tinggi mendadak, atau muncul tanda bahaya seperti nyeri perut
              hebat, muntah terus-menerus, perdarahan, atau sangat lemas, segera ke fasilitas kesehatan terdekat.")
                    ),
                    p(class = "catatan-kecil", "Informasi ini bukan diagnosis. Hubungi tenaga kesehatan untuk pemeriksaan."))
            )
  ),
  
  # ===== Pola & Bukti =====
  nav_panel("Pola & Bukti",
            layout_sidebar(
              fillable = FALSE,
              sidebar = sidebar(width = 270,
                                side_head("Filter Analisis", "Statistik"),
                                selectInput("wil2", "Wilayah", pilihan_semua, selected = "Nasional"),
                                sliderInput("thn2", lbl_slider("Rentang tahun", "lbl_thn2"), min = 2015, max = 2024,
                                            value = c(2015, 2024), sep = "", ticks = FALSE),
                                div(class = "catatan-samping",
                                    "Halaman ini menunjukkan bukti dari data di balik rekomendasi. Kesimpulan ditulis dengan bahasa
             sehari-hari. Detail statistik tersedia bagi yang membutuhkan.")
              ),
              navset_card_tab(
                nav_panel("Naik-turun kasus",
                          uiOutput("kes_desk"),
                          panel("Berapa bulan dengan jumlah kasus tertentu",
                                sub = "Setiap batang menunjukkan berapa bulan yang jumlah kasusnya berada pada rentang itu.
                       Oranye: bulan lonjakan.",
                                plotlyOutput("hist", height = 320)),
                          accordion(open = FALSE,
                                    accordion_panel("Lihat detail statistik",
                                                    tableOutput("desk"),
                                                    p(class = "catatan-kecil", "Indeks dispersi = varians dibagi rata-rata. Nilai jauh di atas 1
                 menandakan variasi kasus jauh lebih besar daripada yang diharapkan distribusi Poisson.")))
                ),
                nav_panel("Pola lonjakan",
                          uiOutput("kes_dist"),
                          panel("Kasus sebenarnya dibanding pola yang diharapkan",
                                sub = "Batang biru: berapa bulan yang kasusnya berada pada rentang itu (kenyataan). Garis oranye: pola
                       sering sepi, kadang melonjak (Binomial Negatif). Garis abu putus-putus: pola bila kasus muncul
                       acak dan merata (Poisson).",
                                plotlyOutput("plot_dist", height = 340),
                                p(class = "catatan-kecil", "Makin dekat garis dengan batang, makin cocok polanya. Bila garis abu
                   melesat keluar grafik di sekitar rata-rata, artinya Poisson menganggap hampir semua bulan
                   kasusnya sama, padahal kenyataannya tersebar lebar.")),
                          accordion(open = FALSE,
                                    accordion_panel("Lihat detail statistik",
                                                    h5("Uji dispersi Poisson"), tableOutput("disp"), textOutput("disp_ket"),
                                                    h5("Poisson vs Binomial Negatif (AIC/BIC lebih kecil = lebih cocok)"), tableOutput("distr"),
                                                    p(class = "catatan-kecil", "Distribusi Binomial tidak diterapkan karena membutuhkan jumlah percobaan
                 (misalnya jumlah penduduk) yang tidak tersedia di dataset.")))
                ),
                nav_panel("Hubungan antarbulan",
                          uiOutput("kes_kor"),
                          div(class = "grid-2",
                              panel("Kasus bulan ini dibanding bulan lalu",
                                    sub = "Tiap titik adalah satu bulan. Makin rapat titik ke garis oranye, makin kuat hubungannya.
                         Titik di atas garis abu putus-putus berarti kasus naik dari bulan sebelumnya.",
                                    plotlyOutput("plot_kor_lag", height = 340)),
                              panel("Kasus dari waktu ke waktu",
                                    sub = "Garis oranye putus-putus adalah kecenderungan lurus jangka panjang. Bila hampir datar,
                         naik-turunnya mengikuti musim, bukan tren naik atau turun.",
                                    plotlyOutput("plot_kor_waktu", height = 340))
                          ),
                          accordion(open = FALSE,
                                    accordion_panel("Lihat detail statistik",
                                                    tableOutput("kor"),
                                                    p(class = "catatan-kecil", "r mendekati +1 atau -1 berarti hubungan kuat, mendekati 0 berarti lemah.
                 Pearson mengukur hubungan garis lurus, Spearman mengukur hubungan urutan. P-value cenderung
                 terlalu optimis karena data bulanan saling berkaitan.")))
                ),
                nav_panel("Bandingkan dua tahun",
                          div(class = "d-flex gap-3",
                              selectInput("thnA", "Tahun A", 2015:2024, selected = 2022),
                              selectInput("thnB", "Tahun B", 2015:2024, selected = 2023)),
                          uiOutput("kes_uji"),
                          panel("Kasus bulanan kedua tahun", plotlyOutput("plot_uji", height = 320)),
                          accordion(open = FALSE,
                                    accordion_panel("Lihat detail statistik",
                                                    tableOutput("uji2"), textOutput("uji2_ket"),
                                                    p(class = "catatan-kecil", "Data bulanan memiliki autokorelasi dan musiman, sehingga asumsi
                 independensi tidak sepenuhnya terpenuhi dan p-value cenderung terlalu optimis.")))
                ),
                nav_panel("Bandingkan wilayah",
                          uiOutput("kes_antar"),
                          panel("Rata-rata kasus bulanan per provinsi",
                                sub = "Kasus belum dibagi jumlah penduduk, sehingga provinsi berpenduduk besar cenderung unggul.
                       Empat provinsi Papua hasil pemekaran dikeluarkan karena datanya hampir seluruhnya nol.",
                                plotlyOutput("antar", height = 800)),
                          accordion(open = FALSE,
                                    accordion_panel("Lihat detail statistik",
                                                    tableOutput("antar_uji"), textOutput("antar_ket"),
                                                    p(class = "catatan-kecil", "Setiap provinsi dihitung sebagai satu pengamatan (rata-rata kasus
                 bulanan), dibandingkan antarkelompok pulau.")))
                )
              )
            )
  ),
  
  # ===== Perkiraan Kasus =====
  nav_panel("Perkiraan Kasus",
            layout_sidebar(
              fillable = FALSE,
              sidebar = sidebar(width = 270,
                                side_head("Model Prediksi", textOutput("tag_h", inline = TRUE)),
                                selectInput("wil3", "Wilayah", pilihan_prediksi, selected = "Nasional"),
                                sliderInput("h", lbl_slider("Jumlah bulan diperkirakan", "lbl_h"), min = 3, max = 12, value = 6, ticks = FALSE),
                                actionButton("hitung", tagList(icon("play"), "Tampilkan perkiraan"), class = "btn-orange w-100"),
                                div(class = "catatan-samping", style = "margin-top:1rem",
                                    "Wilayah utama memakai hasil hitung lengkap. Wilayah lain dihitung dengan mode cepat dan memerlukan
             beberapa detik."),
                                div(class = "catatan-samping",
                                    "Maluku dan provinsi Papua hasil pemekaran tidak tersedia karena data terakhirnya nol.")
              ),
              uiOutput("peringatan_pred"),
              uiOutput("kartu_pred"),
              panel("Kasus sebenarnya dan perkiraan", sub = textOutput("sub_pred", inline = TRUE),
                    legenda = tagList(leg_kotak("#00529B", "Aktual"), leg_garis("Perkiraan"),
                                      leg_kotak("rgba(255,122,0,.35)", "Tebakan masa lalu (uji mundur)")),
                    plotlyOutput("plot_pred", height = 420),
                    p(class = "catatan-kecil", "Garis putus-putus oranye tipis adalah tebakan model pada masa lalu yang
               jawabannya sudah diketahui, dipakai untuk menguji ketepatan.")),
              panel("Perkiraan per bulan", sub = textOutput("sub_tab_pred", inline = TRUE),
                    aksi = downloadButton("unduh_pred", "Unduh perkiraan (Excel)", class = "btn-unduh",
                                          icon = icon("file-excel")),
                    uiOutput("tab_ramalan"),
                    p(class = "catatan-kecil", "Perkiraan hanya petunjuk arah, bukan kepastian. Gunakan bersama kalender
               musim di halaman Rencana Pencegahan. Rentang kemungkinan berarti sekitar 8 dari 10 kali kasus
               sebenarnya diharapkan jatuh di antara dua angka itu.")),
              accordion(open = FALSE,
                        accordion_panel("Lihat detail model dan ketepatannya",
                                        uiOutput("model_info"),
                                        uiOutput("tab_eval"),
                                        p(class = "catatan-kecil", "Setiap metode diuji dengan cara dilatih pada data lama lalu diminta menebak
             beberapa bulan yang jawabannya sudah diketahui. Rata-rata meleset (sMAPE) makin kecil makin tepat.
             Metode dengan selisih besar (RMSE) terkecil dipilih."))
              )
            )
  ),
  
  # ===== Informasi Dataset =====
  nav_panel("Informasi Dataset",
            panel("Sumber dan deskripsi data", uiOutput("meta_tab")),
            panel("Pratinjau data",
                  sub = "Data bulanan yang dipakai aplikasi (sudah dibersihkan). Gunakan kolom filter di atas tabel untuk mencari.",
                  aksi = downloadButton("unduh_data", "Unduh seluruh data (Excel)", class = "btn-unduh",
                                        icon = icon("file-excel")),
                  DTOutput("pratinjau")),
            panel("Kelengkapan data per provinsi",
                  DTOutput("kelengkapan"),
                  p(class = "catatan-kecil", "Bulan hilang = bulan yang tidak tercatat. Bulan nol = bulan dengan nilai 0
             (bisa berarti tidak ada pelaporan). Layak diperkirakan bila tersedia minimal 48 bulan.")),
            div(class = "grid-2",
                panel("Variabel yang digunakan",
                      tags$ul(
                        tags$li("adm_1_name: nama provinsi (diseragamkan menjadi 38 provinsi)"),
                        tags$li("calendar_start_date / calendar_end_date: periode data (bulanan)"),
                        tags$li("Year: tahun pencatatan"),
                        tags$li("dengue_total: jumlah kasus dengue yang dilaporkan"),
                        tags$li("T_res / S_res: resolusi waktu dan wilayah (dipakai hanya Month + Admin1 dan Month + Admin0)")
                      )),
                panel("Keterbatasan data",
                      tags$ul(
                        tags$li("Tidak ada data tingkat kabupaten/kota."),
                        tags$li("Februari 2016 dan September 2020 tidak tersedia untuk provinsi (diisi interpolasi linear untuk analisis deret waktu)."),
                        tags$li("Data provinsi berakhir Juli 2024 (Papua dan Papua Barat lebih awal); data nasional berakhir Oktober 2024."),
                        tags$li("Bulan terakhir bisa belum lengkap karena keterlambatan pelaporan dan dikeluarkan otomatis dari analisis dan prediksi bila anjlok tidak wajar. Bulan hasil interpolasi hanya dipakai untuk prediksi dan kalender musim, tidak dihitung dalam total dan statistik."),
                        tags$li("Empat provinsi Papua hasil pemekaran hampir seluruhnya bernilai nol (belum ada pelaporan sendiri)."),
                        tags$li("Kasus yang dilaporkan tidak menggambarkan seluruh infeksi sebenarnya, dan definisi kasus bisa berbeda antarwilayah.")
                      ))
            )
  ),
  
  # ===== Tentang Pengembang =====
  nav_panel("Tentang Pengembang",
            div(class = "panel", style = "max-width: 900px; margin: 0 auto;",
                div(style = "display:flex; align-items:center; gap:1rem; padding-bottom:1rem; border-bottom:1px solid var(--garis);",
                    tags$img(src = "logo_besar.png", alt = "Logo DengueLens", height = 84, style = "display:block;"),
                    div(
                      h2(style = "margin:0; font-weight:700;", "DengueLens"),
                      p(class = "catatan-kecil", style = "margin:.2rem 0 0;",
                        "Aplikasi analisis dan prediksi tren kasus DBD untuk pencegahan dini • Dibangun dengan R Shiny")
                    )
                ),
                
                div(style = "padding:1rem 0; border-bottom:1px solid var(--garis);",
                    h5(style = "margin-bottom:.8rem;", "Pengembang"),
                    p(strong("Hanifi Raditya Nasution")),
                    p(strong("Harits Nur Allam Muhammad")),
                    p(strong("Muhammad Akmal Romdoni")),
                    p("Program Studi Rekayasa Perangkat Lunak"),
                    p(style = "margin-bottom:0;", "Kampus UPI di Cibiru, Universitas Pendidikan Indonesia")
                ),
                
                div(style = "padding:1rem 0; border-bottom:1px solid var(--garis);",
                    h5(style = "margin-bottom:.8rem;", "Dosen Pengembang"),
                    p(style = "margin-bottom:0;", strong("Dr. Muh. Asriadi AM, M.Pd."))
                ),
                
                div(style = "padding-top:1rem;",
                    h5(style = "margin-bottom:.8rem;", "Ruang Lingkup"),
                    p("Pola musiman dan kalender kewaspadaan DBD, status kasus terakhir, rekomendasi pencegahan (apa yang
           dilakukan, kapan, dan dasar analisisnya), statistik deskriptif, distribusi probabilitas (Poisson dan
           Binomial Negatif), korelasi, uji hipotesis, analisis deret waktu untuk perkiraan kasus, serta ekspor
           hasil ke Excel (.xlsx)."),
                    p(class = "catatan-kecil",
                      "Sumber data: OpenDengue (WHO SEARO), 2015 sampai 2024, tingkat provinsi. Dikembangkan untuk mata kuliah
           Probabilitas dan Statistika."),
                    p(class = "catatan-kecil", style = "margin-top:.3rem;",
                      "Rekomendasi berasal dari pola historis dan pedoman umum pengendalian DBD. Aplikasi ini bukan sistem
           peringatan wabah resmi dan bukan pengganti informasi dari instansi kesehatan.")
                )
            )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {
  
  observeEvent(input$mulai,  nav_select("nav", "Rencana Pencegahan"))
  observeEvent(input$mulai2, nav_select("nav", "Dashboard"))
  
  output$lbl_thn  <- renderText(paste(input$thn[1], "–", input$thn[2]))
  output$lbl_thn2 <- renderText(paste(input$thn2[1], "–", input$thn2[2]))
  output$lbl_h    <- renderText(paste(input$h, "bulan"))
  output$tag_h    <- renderText(paste(input$h, "bln"))
  
    # Referensi koordinat titik tengah 38 provinsi Indonesia
    koordinat_prov <- tibble::tibble(
      provinsi = c(
        "Aceh", "Sumatera Utara", "Sumatera Barat", "Riau", "Jambi",
        "Sumatera Selatan", "Bengkulu", "Lampung", "Kepulauan Bangka Belitung", "Kepulauan Riau",
        "DKI Jakarta", "Jawa Barat", "Jawa Tengah", "DI Yogyakarta", "Jawa Timur", "Banten",
        "Bali", "Nusa Tenggara Barat", "Nusa Tenggara Timur",
        "Kalimantan Barat", "Kalimantan Tengah", "Kalimantan Selatan", "Kalimantan Timur", "Kalimantan Utara",
        "Sulawesi Utara", "Sulawesi Tengah", "Sulawesi Selatan", "Sulawesi Tenggara", "Gorontalo", "Sulawesi Barat",
        "Maluku", "Maluku Utara",
        "Papua", "Papua Barat", "Papua Selatan", "Papua Tengah", "Papua Pegunungan", "Papua Barat Daya"
      ),
      lat = c(
        4.6951, 2.1154, -0.7399, 0.2933, -1.6101,
        -3.3194, -3.7928, -4.5586, -2.7411, 3.9457,
        -6.2088, -6.9175, -7.1510, -7.7956, -7.5361, -6.4058,
        -8.4095, -8.6529, -8.6574,
        -0.2788, -1.6815, -3.0926, 0.5387, 3.0731,
        0.6247, -1.4300, -3.6688, -4.1449, 0.6999, -2.8441,
        -3.2385, 1.5709,
        -4.2699, -1.3361, -7.7523, -3.9985, -4.3422, -1.2756
      ),
      lng = c(
        96.7494, 99.5451, 100.8000, 101.7068, 103.6131,
        104.9145, 102.2608, 105.4068, 106.4406, 108.1429,
        106.8456, 107.6191, 110.1403, 110.3695, 112.2384, 106.0640,
        115.1889, 117.3616, 121.0794,
        111.4753, 113.3824, 115.2838, 116.4194, 116.0414,
        123.9750, 121.4456, 119.9741, 122.1746, 122.4467, 119.2321,
        130.1453, 127.8088,
        138.0804, 133.1747, 139.6716, 136.3534, 139.0694, 131.6634
      )
    )
    
    # Gabungkan data kasus_prov dari dbd.sqlite dengan koordinat provinsi
    data_titik_dbd <- reactive({
      n_bulan <- as.integer(input$filter_hari_peta %||% 1)
      
      df <- kasus_prov |>
        dplyr::arrange(provinsi, tanggal) |>
        dplyr::group_by(provinsi) |>
        dplyr::summarise(
          kasus_terkini = sum(tail(kasus, n_bulan), na.rm = TRUE),
          tanggal_akhir = max(tanggal, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::left_join(koordinat_prov, by = "provinsi") |>
        dplyr::filter(!is.na(lat), !is.na(lng), kasus_terkini > 0)
      
      # Hitung ambang kuantil untuk kategori status kerawanan
      q75 <- quantile(df$kasus_terkini, 0.75, na.rm = TRUE)
      q40 <- quantile(df$kasus_terkini, 0.40, na.rm = TRUE)
      
      df <- df |>
        dplyr::mutate(
          status = dplyr::case_when(
            kasus_terkini >= q75 ~ "Klaster Hotspot (KLB)",
            kasus_terkini >= q40 ~ "Titik Kasus Baru",
            TRUE                 ~ "Kerawanan Sedang"
          )
        )
      
      if (!is.null(input$filter_prov_peta) && input$filter_prov_peta != "Semua Provinsi") {
        df <- df |> dplyr::filter(provinsi == input$filter_prov_peta)
      }
      
      df
    })
    
    # Sinkronkan pilihan dropdown provinsi dengan isi prov_ref dari dbd.sqlite
    observe({
      updateSelectInput(
        session,
        "filter_prov_peta",
        choices = c("Semua Provinsi", sort(unique(prov_ref$provinsi))),
        selected = "Semua Provinsi"
      )
    })
    
    output$total_titik_dbd <- renderText({
      df <- data_titik_dbd()
      paste0(format(sum(df$kasus_terkini, na.rm = TRUE), big.mark = ","), " Kasus")
    })
    
    output$klaster_terbanyak_dbd <- renderText({
      df <- data_titik_dbd() |> dplyr::arrange(dplyr::desc(kasus_terkini))
      top3 <- head(df$provinsi, 3)
      if (length(top3) == 0) return("-")
      paste(top3, collapse = ", ")
    })
    
    output$peta_dbd_beranda <- renderLeaflet({
      df <- data_titik_dbd()
      
      warna_titik <- dplyr::case_when(
        df$status == "Klaster Hotspot (KLB)" ~ "#ef4444",
        df$status == "Titik Kasus Baru"      ~ "#f97316",
        TRUE                                 ~ "#eab308"
      )
      
      m <- leaflet(df) |>
        addTiles() |>
        addCircleMarkers(
          lng = ~lng,
          lat = ~lat,
          radius = ~pmax(6, pmin(22, sqrt(kasus_terkini) * 0.45)),
          color = warna_titik,
          fillColor = warna_titik,
          fillOpacity = 0.7,
          stroke = TRUE,
          weight = 2,
          popup = ~paste0(
            "<strong>", provinsi, "</strong><br>",
            "Status: ", status, "<br>",
            "Total Kasus (", input$filter_hari_peta, " bln terakhir): <b>",
            format(kasus_terkini, big.mark = ","), "</b><br>",
            "<small>Data terakhir: ", tanggal_akhir, "</small>"
          )
        ) |>
        addLegend(
          position = "bottomleft",
          colors = c("#ef4444", "#f97316", "#eab308"),
          labels = c("Klaster Hotspot (Tinggi)", "Kasus Menengah", "Kerawanan Rendah-Sedang"),
          opacity = 0.85
        )
      
      # Auto-zoom ke provinsi terpilih atau tampilkan seluruh Indonesia
      if (!is.null(input$filter_prov_peta) && input$filter_prov_peta != "Semua Provinsi" && nrow(df) == 1) {
        m <- m |> setView(lng = df$lng[1], lat = df$lat[1], zoom = 7)
      } else {
        m <- m |> fitBounds(lng1 = 95.0, lat1 = -11.0, lng2 = 141.0, lat2 = 6.0)
      }
      
      m
    })
  
  # =============== Beranda ===============
  output$hero_ringkasan <- renderUI({
    kn <- kw_semua[["Nasional"]]
    req(!is.null(kn))
    f <- coalesce(kn$indeks$fase[b_now], "-"); m <- kn$musim
    stt <- map_chr(prov_kw, \(k) k$status$status %||% "Belum cukup data")
    div(class = "hero-ringkasan",
        div(class = "hero-ring-head", span(paste("Ringkasan Nasional ·", bln[b_now])), HTML(badge(f, jenis_fase(f)))),
        div(class = "hero-ring-grid",
            div(class = "mini", div(class = "mini-label", "Provinsi Siaga"),
                div(class = "mini-nilai merah", sum(stt == "Siaga"))),
            div(class = "mini", div(class = "mini-label", "Provinsi Waspada"),
                div(class = "mini-nilai oranye", sum(stt == "Waspada")))),
        p(class = "hero-ring-teks",
          if (!is.null(m)) paste0("Musim tinggi nasional umumnya berlangsung ", gsub(" sampai ", "–", m$rentang),
                                  ". Masa persiapan dimulai ", BULAN_PERSIAPAN, " bulan sebelumnya.")
          else "Pola musim yang jelas belum terlihat pada data nasional.")
    )
  })
  
  # =============== Dashboard ===============
  d_dash <- reactive({
    get_bersih(input$wil) |> filter(tahun >= input$thn[1], tahun <= input$thn[2])
  })
  
  output$headline_dash <- renderUI({
    kn <- kw_semua[["Nasional"]]
    req(!is.null(kn))
    f <- kn$indeks$fase[b_now]; m <- kn$musim
    stt <- map_chr(prov_kw, \(k) k$status$status %||% "Belum cukup data")
    teks <- paste0(
      "Secara nasional, ", NAMA_BULAN[b_now], " berada di fase ", tolower(coalesce(f, "-")), ". ",
      if (!is.null(m)) paste0("Musim tinggi biasanya ", gsub(" sampai ", " – ", m$rentang), ". ") else "",
      "Dari ", length(stt), " provinsi, ", sum(stt == "Siaga"), " berstatus Siaga dan ", sum(stt == "Waspada"),
      " Waspada menurut data terakhir masing-masing.")
    banner("bullhorn", teks)
  })
  
  output$kartu <- renderUI({
    d <- d_dash(); req(nrow(d) > 0)
    x <- d$kasus
    puncak <- d |> group_by(bulan) |> summarise(r = mean(kasus), .groups = "drop") |>
      slice_max(r, n = 1, with_ties = FALSE)
    st <- kw_semua[[input$wil]]$status
    status_txt <- st$status %||% "Belum cukup data"
    stat_grid(
      stat_card("Total kasus", fmt(sum(x)), paste(min(d$tahun), "sampai", max(d$tahun)), "chart-simple"),
      stat_card("Rata-rata per bulan", fmt(mean(x)), "kasus per bulan", "chart-bar"),
      stat_card("Bulan paling tinggi", NAMA_BULAN[puncak$bulan], paste(fmt(puncak$r), "kasus rata-rata"), "chart-line"),
      stat_card("Status kasus terakhir", status_txt, sub_status(st), "triangle-exclamation",
                badge_teks = if (!is.null(st)) fmt(st$kasus), tema = tema_status(status_txt))
    )
  })
  
  output$sub_tahunan <- renderText(paste0("Total kasus tahunan (", input$thn[1], "–", input$thn[2], ")"))
  output$sub_tren    <- renderText(paste("Kasus DBD bulanan:", input$wil))
  
  output$tahunan <- renderPlotly({
    d <- d_dash(); req(nrow(d) > 0)
    t <- d |> group_by(tahun) |>
      summarise(total = sum(kasus), n_bulan = n(), .groups = "drop") |>
      mutate(warna = ifelse(n_bulan == 12, "#00529B", "#C4C7CC"),
             teks = paste0(tahun, ": ", fmt(total), " kasus (", n_bulan, " bulan data)"))
    plot_ly(t, x = ~factor(tahun), y = ~total, type = "bar", marker = list(color = ~warna),
            text = ~teks, hoverinfo = "text") |>
      tema_plot() |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Total kasus"))
  })
  
  output$perhatian <- renderUI({
    t <- tabel_prioritas(kw_semua, b_now) |> head(6)
    tabel_html(transmute(t, Provinsi, Fase = `Fase bulan ini`, Status = badge_status(`Status kasus terakhir`)),
               html_cols = "Status")
  })
  
  output$tren <- renderPlotly({
    d <- d_dash(); req(nrow(d) > 0)
    puncak <- d |> group_by(tahun) |> slice_max(kasus, n = 1, with_ties = FALSE) |> ungroup()
    plot_ly(d, x = ~tanggal, y = ~kasus, type = "scatter", mode = "lines", fill = "tozeroy",
            fillcolor = "rgba(0,82,155,.10)", line = list(color = "#00529B", width = 2),
            hovertemplate = "%{x|%b %Y}: %{y:,.0f} kasus<extra></extra>") |>
      add_markers(data = puncak, x = ~tanggal, y = ~kasus, marker = list(color = "#FF7A00", size = 8),
                  hovertemplate = "Puncak %{x|%b %Y}: %{y:,.0f} kasus<extra></extra>", inherit = FALSE) |>
      tema_plot() |>
      layout(showlegend = FALSE, xaxis = list(title = ""), yaxis = list(title = "Jumlah kasus"))
  })
  
  output$musiman <- renderPlotly({
    d <- d_dash(); req(nrow(d) > 0)
    m <- d |> group_by(bulan) |> summarise(rata2 = mean(kasus), .groups = "drop") |>
      mutate(nama = factor(bln[bulan], levels = bln),
             warna = ifelse(rata2 >= AMBANG_MUSIM * mean(rata2), "#FF7A00", "#00529B"),
             teks = paste0(NAMA_BULAN[bulan], ": ", fmt(rata2), " kasus rata-rata"))
    plot_ly(m, x = ~nama, y = ~rata2, type = "bar", marker = list(color = ~warna),
            text = ~teks, hoverinfo = "text") |>
      tema_plot() |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Rata-rata kasus"))
  })
  
  output$heat <- renderPlotly({
    plot_ly(x = NAMA_BULAN, y = rownames(mat_heat), z = mat_heat, type = "heatmap",
            colorscale = skala_heat, zmin = 0, zmax = 2, showscale = FALSE, xgap = 3, ygap = 3,
            hovertemplate = "%{y} · %{x}<br>%{z:.2f} kali rata-rata tahunan<extra></extra>") |>
      tema_plot() |>
      layout(margin = list(l = 160, r = 10, t = 10, b = 30),
             xaxis = list(title = "", side = "top", categoryorder = "array", categoryarray = NAMA_BULAN),
             yaxis = list(title = "", autorange = "reversed", categoryorder = "array",
                          categoryarray = rownames(mat_heat), gridcolor = "rgba(0,0,0,0)"))
  })
  
  # =============== Rencana Pencegahan ===============
  kw <- reactive({
    k <- kw_semua[[input$wil_r]]
    validate(need(!is.null(k), "Data wilayah ini belum cukup untuk membuat kalender musim."))
    k
  })
  bln_r <- reactive(as.integer(input$bulan_r))
  
  info_r <- reactive({
    k <- kw(); b <- bln_r(); f <- k$indeks$fase[b]; st <- k$status; m <- k$musim
    status_txt <- st$status %||% "Belum cukup data"
    mulai_val <- "-"; mulai_sub <- ""
    if (!is.null(m) && !is.na(f)) {
      nxt <- mulai_berikutnya(m, b)
      ps  <- awal_persiapan(nxt, m$bulan_persiapan)
      mulai_val <- switch(f, "Persiapan" = "Sekarang", "Musim tinggi" = "Sedang berlangsung", NAMA_BULAN[ps])
      mulai_sub <- paste0("Musim tinggi biasanya mulai ", NAMA_BULAN[nxt])
    }
    list(k = k, b = b, f = f, st = st, m = m, status_txt = status_txt,
         mulai_val = mulai_val, mulai_sub = mulai_sub)
  })
  
  output$headline_r <- renderUI({
    k <- kw(); b <- bln_r(); f <- k$indeks$fase[b]; m <- k$musim
    teks <- if (is.null(m) || is.na(f)) {
      "Pola musim yang jelas belum terlihat pada data wilayah ini."
    } else {
      nxt <- mulai_berikutnya(m, b)
      ps  <- awal_persiapan(nxt, m$bulan_persiapan)
      switch(f,
             "Musim tinggi" = paste0(NAMA_BULAN[b], " biasanya termasuk musim tinggi kasus DBD (", m$rentang,
                                     "). Pertahankan PSN dan perkuat pemantauan kasus."),
             "Persiapan"    = paste0("Saatnya bersiap. Musim tinggi biasanya mulai ", NAMA_BULAN[nxt],
                                     " (", (nxt - b) %% 12, " bulan lagi). Lakukan persiapan sekarang."),
             paste0(NAMA_BULAN[b], " masih di luar musim tinggi. Mulai bersiap pada ", NAMA_BULAN[ps],
                    " (", (ps - b) %% 12, " bulan lagi).")
      )
    }
    banner("calendar-check", teks)
  })
  
  output$kartu_r <- renderUI({
    i <- info_r()
    stat_grid(tiga = TRUE,
              stat_card(paste("Fase", NAMA_BULAN[i$b]), if (is.na(i$f)) "-" else i$f,
                        "menurut pola tahun-tahun sebelumnya", "calendar", tema = tema_fase(i$f)),
              stat_card("Status kasus terakhir", i$status_txt,
                        paste(sub_status(i$st), "-", keterangan_status(i$status_txt)), "triangle-exclamation",
                        badge_teks = if (!is.null(i$st)) fmt(i$st$kasus), tema = tema_status(i$status_txt)),
              stat_card("Mulai bersiap", i$mulai_val, i$mulai_sub, "flag")
    )
  })
  
  output$peringatan_data_r <- renderUI({
    st <- kw()$status; req(st)
    usia <- as.integer(interval(floor_date(st$tanggal, "month"), floor_date(Sys.Date(), "month")) %/% months(1))
    if (usia > 3) {
      peringatan("Perhatikan umur data.",
                 paste0("Data kasus terakhir yang tersedia adalah ", NAMA_BULAN[month(st$tanggal)], " ", year(st$tanggal),
                        " (", usia, " bulan lalu). Status kasus mencerminkan periode itu, bukan kondisi hari ini. ",
                        "Fase musim tetap berlaku untuk bulan yang dipilih karena berasal dari pola tahunan."))
    }
  })
  
  output$sub_kalender <- renderText({
    paste0("Indeks musiman ", input$wil_r, " (1,0 = rata-rata tahunan, garis putus-putus = ambang ",
           format(AMBANG_MUSIM, decimal.mark = ","), ")")
  })
  
  output$kalender_r <- renderPlotly({
    k <- kw(); b <- bln_r()
    cols <- c("Musim tinggi" = "#B42318", "Persiapan" = "#FF7A00", "Di luar musim" = "#1E7A4C")
    idx <- k$indeks |>
      mutate(nama = factor(NAMA_BULAN[bulan], levels = NAMA_BULAN),
             warna = unname(cols[fase]),
             tepi = ifelse(bulan == b, "#111827", "rgba(0,0,0,0)"),
             teks = paste0(NAMA_BULAN[bulan], ": ", format(round(indeks, 2), decimal.mark = ","),
                           " kali rata-rata tahunan (", fase, ")"))
    plot_ly(idx, x = ~nama, y = ~indeks, type = "bar", text = ~teks, hoverinfo = "text",
            marker = list(color = ~warna, line = list(color = ~tepi, width = 2.5))) |>
      tema_plot() |>
      layout(xaxis = list(title = "", categoryorder = "array", categoryarray = NAMA_BULAN),
             yaxis = list(title = "Indeks musiman"),
             shapes = list(
               list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = 1, y1 = 1,
                    line = list(color = "#C4C7CC", width = 1)),
               list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = k$ambang, y1 = k$ambang,
                    line = list(dash = "dash", color = "#6B7280", width = 1))))
  })
  
  output$sub_aksi <- renderText({
    paste0("Rekomendasi tindakan untuk fase ", coalesce(kw()$indeks$fase[bln_r()], "-"), " (", NAMA_BULAN[bln_r()], ")")
  })
  
  aksi_tbl <- reactive({
    k <- kw(); b <- bln_r()
    rekomendasi(k$indeks$fase[b], k$status, k$musim, b, k$r_lag)
  })
  aksi_tampil <- reactive({
    aksi_tbl() |> select(Waktu = Kapan, Tindakan, `Alasan dari data` = `Dasar analisis`)
  })
  output$aksi_r <- renderUI(tabel_html(aksi_tampil()))
  
  output$sub_prioritas <- renderText(
    paste0("Diurutkan dari yang paling perlu perhatian pada bulan ", NAMA_BULAN[bln_r()]))
  
  prioritas_tbl <- reactive(tabel_prioritas(kw_semua, bln_r()))
  output$prioritas_r <- renderUI({
    t <- prioritas_tbl()
    nf <- paste("Fase", NAMA_BULAN[bln_r()])
    df <- transmute(t, Provinsi, Fase = badge_fase(`Fase bulan ini`), `Status kasus` = badge_status(`Status kasus terakhir`),
                    `Data terakhir` = fmt_bulan_str(`Data terakhir`), `Mulai bersiap`)
    names(df)[2] <- nf
    tabel_html(df, html_cols = c(nf, "Status kasus"), mono_cols = "Data terakhir")
  })
  
  output$detail_r <- renderUI({
    df <- kw()$indeks |>
      transmute(Bulan = NAMA_BULAN[bulan],
                `Indeks musiman` = format(round(indeks, 2), decimal.mark = ","),
                `Rata-rata kasus` = format(round(rata_kasus), big.mark = ".", decimal.mark = ",", trim = TRUE),
                Fase = badge_fase(coalesce(fase, "-")))
    tabel_html(df, html_cols = "Fase", mono_cols = c("Indeks musiman", "Rata-rata kasus"))
  })
  
  # --- Unduh Excel: rencana pencegahan ---
  output$unduh_rencana <- downloadHandler(
    filename = function() paste0("rencana-pencegahan-", slug(input$wil_r), "-", slug(NAMA_BULAN[bln_r()]), ".xlsx"),
    content = function(file) {
      i <- info_r(); k <- i$k
      ringkas <- tibble(
        Keterangan = c("Wilayah", "Bulan perencanaan", "Fase bulan ini", "Status kasus terakhir", "Keterangan status",
                       "Data kasus terakhir", "Mulai bersiap", "Musim tinggi biasanya", "Diunduh pada"),
        Nilai = c(input$wil_r, NAMA_BULAN[i$b], coalesce(i$f, "-"), i$status_txt, keterangan_status(i$status_txt),
                  sub_status(i$st),
                  paste0(i$mulai_val, if (nzchar(i$mulai_sub)) paste0(" (", i$mulai_sub, ")") else ""),
                  if (is.null(i$m)) "-" else i$m$rentang, format(Sys.Date(), "%d-%m-%Y")))
      kalender <- k$indeks |>
        transmute(Bulan = NAMA_BULAN[bulan], `Indeks musiman` = round(indeks, 2),
                  `Rata-rata kasus` = round(rata_kasus), Fase = fase)
      cat_umum <- c("Usulan berdasarkan pola historis dan pedoman umum pengendalian DBD, bukan instruksi resmi.",
                    "Cocokkan dengan pedoman Kemenkes dan dinas kesehatan setempat.",
                    "Sumber data: OpenDengue (WHO SEARO), 2015 sampai 2024.")
      tulis_excel(file,
                  lembar = list(
                    "Ringkasan" = lembar_xl(ringkas, cat_umum),
                    "Rencana Pencegahan" = lembar_xl(aksi_tampil(), cat_umum),
                    "Kalender Musim" = lembar_xl(kalender,
                                                 "Indeks musiman 1,0 = rata-rata satu tahun. Bulan dengan indeks 1,2 atau lebih disebut musim tinggi.")),
                  judul = paste("Rencana Pencegahan DBD -", input$wil_r, "-", NAMA_BULAN[i$b]))
    })
  
  # --- Unduh Excel: prioritas provinsi ---
  output$unduh_prioritas <- downloadHandler(
    filename = function() paste0("prioritas-provinsi-", slug(NAMA_BULAN[bln_r()]), ".xlsx"),
    content = function(file) {
      df <- prioritas_tbl() |>
        mutate(`Data terakhir` = fmt_bulan_str(`Data terakhir`)) |>
        rename(!!paste("Fase", NAMA_BULAN[bln_r()]) := `Fase bulan ini`)
      tulis_excel(file,
                  lembar = list("Prioritas Provinsi" = lembar_xl(df,
                                                                 "Diurutkan dari yang paling perlu perhatian. Status kasus mengikuti data terakhir tiap provinsi.",
                                                                 "Bukan sistem peringatan wabah resmi. Cocokkan dengan pedoman Kemenkes dan dinas kesehatan setempat.",
                                                                 "Sumber data: OpenDengue (WHO SEARO), 2015 sampai 2024.")),
                  judul = paste("Prioritas Provinsi DBD -", NAMA_BULAN[bln_r()]))
    })
  
  # =============== Pola & Bukti ===============
  d2 <- reactive({
    get_bersih(input$wil2) |> filter(tahun >= input$thn2[1], tahun <= input$thn2[2])
  })
  
  output$kes_desk <- renderUI({ req(nrow(d2()) > 0); kotak(jelaskan_deskriptif(d2()$kasus)) })
  
  output$desk <- renderTable({
    aman({
      statistik_deskriptif(d2()$kasus) |>
        mutate(across(everything(), as.numeric)) |>
        pivot_longer(everything(), names_to = "Ukuran", values_to = "Nilai") |>
        mutate(Ukuran = recode(Ukuran, n = "Jumlah bulan", total = "Total kasus",
                               rata2 = "Rata-rata", median = "Median", modus = "Modus",
                               minimum = "Minimum", maksimum = "Maksimum", varians = "Varians",
                               sd = "Standar deviasi", kv_persen = "Koefisien variasi (%)",
                               indeks_dispersi = "Indeks dispersi"),
               Nilai = format(round(Nilai, 2), big.mark = ".", decimal.mark = ",", trim = TRUE))
    })
  })
  
  output$hist <- renderPlotly({
    d <- d2(); req(nrow(d) > 0)
    h <- hist(d$kasus, plot = FALSE)
    tab <- tibble(mid = h$mids, n = h$counts, kiri = head(h$breaks, -1), kanan = h$breaks[-1])
    batas <- mean(d$kasus) + 1.5 * sd(d$kasus)
    top2 <- order(tab$n, decreasing = TRUE)[1:min(2, nrow(tab))]
    tab <- tab |>
      mutate(warna = case_when(mid >= batas ~ "#FF7A00",
                               row_number() %in% top2 ~ "#00529B",
                               TRUE ~ "#3E6FA8"),
             lebar = (kanan - kiri) * 0.94,
             teks = paste0(fmt(kiri), " sampai ", fmt(kanan), " kasus: ", n, " bulan"))
    plot_ly(tab, x = ~mid, y = ~n, type = "bar", width = NULL, marker = list(color = ~warna),
            text = ~teks, hoverinfo = "text") |>
      tema_plot() |>
      layout(showlegend = FALSE,
             xaxis = list(title = "Kasus per bulan"), yaxis = list(title = "Jumlah bulan"))
  })
  
  output$kes_dist <- renderUI({
    disp <- aman(uji_dispersi_poisson(d2()$kasus))
    kotak(jelaskan_distribusi(disp))
  })
  
  # Kenyataan (batang) vs pola Poisson dan Binomial Negatif (jumlah bulan yang diharapkan per rentang)
  output$plot_dist <- renderPlotly({
    x <- round(d2()$kasus); x <- x[!is.na(x)]
    req(length(x) >= 10)
    bd <- aman(bandingkan_distribusi(x))
    h <- hist(x, plot = FALSE)
    n <- length(x)
    lam <- unname(bd$fit_pois$estimate["lambda"])
    tab <- tibble(mid = h$mids, kiri = head(h$breaks, -1), kanan = h$breaks[-1], obs = h$counts) |>
      mutate(pois = n * (ppois(kanan, lam) - ppois(kiri, lam)))
    ada_nb <- !is.null(bd$fit_nb)
    if (ada_nb) {
      sz <- unname(bd$fit_nb$estimate["size"]); mu <- unname(bd$fit_nb$estimate["mu"])
      tab <- tab |> mutate(nb = n * (pnbinom(kanan, size = sz, mu = mu) - pnbinom(kiri, size = sz, mu = mu)))
    }
    tab <- tab |>
      mutate(t_obs = paste0(fmt(kiri), " sampai ", fmt(kanan), " kasus: ", obs, " bulan (kenyataan)"),
             t_pois = paste0(fmt(kiri), " sampai ", fmt(kanan), " kasus: ", round(pois, 1), " bulan menurut Poisson"))
    ymax <- max(tab$obs) * 1.5
    
    p <- plot_ly(tab, x = ~mid, y = ~obs, type = "bar", name = "Kenyataan",
                 marker = list(color = "#3E6FA8"), text = ~t_obs, hoverinfo = "text")
    p <- p |> add_trace(x = ~mid, y = ~pois, type = "scatter", mode = "lines+markers", name = "Poisson",
                        line = list(color = "#6B7280", dash = "dash", width = 2),
                        marker = list(color = "#6B7280", size = 6), text = ~t_pois, hoverinfo = "text")
    if (ada_nb) {
      tab <- tab |> mutate(t_nb = paste0(fmt(kiri), " sampai ", fmt(kanan), " kasus: ", round(nb, 1),
                                         " bulan menurut Binomial Negatif"))
      p <- p |> add_trace(data = tab, x = ~mid, y = ~nb, type = "scatter", mode = "lines+markers",
                          name = "Binomial Negatif", line = list(color = "#FF7A00", width = 2.5),
                          marker = list(color = "#FF7A00", size = 7), text = ~t_nb, hoverinfo = "text")
    }
    anotasi <- NULL
    if (max(tab$pois) > ymax) {
      anotasi <- list(list(x = tab$mid[which.max(tab$pois)], y = ymax, text = "Poisson: hampir semua bulan di sini",
                           showarrow = TRUE, arrowhead = 2, ax = 90, ay = 25, font = list(size = 11, color = "#374151")))
    }
    p |> tema_plot() |>
      layout(xaxis = list(title = "Kasus per bulan"),
             yaxis = list(title = "Jumlah bulan", range = c(0, ymax)),
             legend = list(orientation = "h", y = -0.2), annotations = anotasi, bargap = 0.05)
  })
  
  output$disp <- renderTable({
    aman({
      uji_dispersi_poisson(d2()$kasus) |>
        transmute(n, rata2 = round(rata2, 1), varians = round(varians, 1),
                  indeks_dispersi = round(indeks_dispersi, 1),
                  p_value = ifelse(p_value < 2.2e-16, "< 2.2e-16",
                                   format(p_value, digits = 3, scientific = TRUE)))
    })
  })
  output$disp_ket <- renderText({ aman(uji_dispersi_poisson(d2()$kasus)$kesimpulan) })
  output$distr <- renderTable({
    aman({
      bandingkan_distribusi(d2()$kasus)$tabel |> mutate(aic = round(aic, 1), bic = round(bic, 1))
    })
  })
  
  output$kes_kor <- renderUI({
    d <- d2()
    kotak(aman(jelaskan_korelasi(d$kasus, d$tanggal)))
  })
  
  # Kasus bulan ini vs bulan lalu (satu titik = satu bulan)
  output$plot_kor_lag <- renderPlotly({
    d <- d2(); req(nrow(d) >= 6)
    p <- tibble(tanggal = tail(d$tanggal, -1), lalu = head(d$kasus, -1), kini = tail(d$kasus, -1)) |>
      mutate(teks = paste0(NAMA_BULAN[month(tanggal)], " ", year(tanggal), ": ", fmt(kini),
                           " kasus (bulan lalu ", fmt(lalu), ")"))
    fit <- lm(kini ~ lalu, data = p)
    gr <- tibble(lalu = range(p$lalu))
    gr$kini <- as.numeric(predict(fit, newdata = gr))
    batas <- range(c(p$lalu, p$kini))
    plot_ly() |>
      add_lines(x = batas, y = batas, line = list(color = "#9CA3AF", dash = "dash", width = 1),
                hoverinfo = "skip", showlegend = FALSE) |>
      add_markers(data = p, x = ~lalu, y = ~kini, marker = list(color = "#00529B", size = 7, opacity = 0.7),
                  text = ~teks, hoverinfo = "text", showlegend = FALSE) |>
      add_lines(data = gr, x = ~lalu, y = ~kini, line = list(color = "#FF7A00", width = 2.5),
                hoverinfo = "skip", showlegend = FALSE) |>
      tema_plot() |>
      layout(xaxis = list(title = "Kasus bulan lalu"), yaxis = list(title = "Kasus bulan ini"))
  })
  
  # Kasus dari waktu ke waktu dengan garis kecenderungan lurus
  output$plot_kor_waktu <- renderPlotly({
    d <- d2(); req(nrow(d) >= 6)
    fit <- lm(kasus ~ as.numeric(tanggal), data = d)
    d$tren <- as.numeric(fitted(fit))
    plot_ly(d, x = ~tanggal, y = ~kasus, type = "scatter", mode = "lines",
            line = list(color = "#00529B", width = 2), showlegend = FALSE,
            hovertemplate = "%{x|%b %Y}: %{y:,.0f} kasus<extra></extra>") |>
      add_lines(y = ~tren, line = list(color = "#FF7A00", dash = "dash", width = 2.5),
                hoverinfo = "skip", showlegend = FALSE) |>
      tema_plot() |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Kasus per bulan"))
  })
  
  output$kor <- renderTable({
    aman({
      x <- d2()$kasus
      bind_rows(
        korelasi_antarperiode(x, 1) |> mutate(hubungan = "Kasus vs bulan sebelumnya") |> select(-lag),
        korelasi_waktu(d2()$tanggal, x) |> mutate(hubungan = "Kasus vs waktu")
      ) |>
        transmute(hubungan, metode, r = round(r, 3), p_value = format(p_value, digits = 3, scientific = TRUE), n)
    })
  })
  
  d_uji <- reactive({
    a <- as.integer(input$thnA); b <- as.integer(input$thnB)
    validate(need(a != b, "Pilih dua tahun yang berbeda."))
    get_bersih(input$wil2) |> filter(tahun %in% c(a, b))
  })
  uji2 <- reactive({ d <- d_uji(); aman(uji_beda(d$kasus, d$tahun)) })
  
  output$kes_uji <- renderUI({
    kotak(jelaskan_uji(uji2(), d_uji(), as.integer(input$thnA), as.integer(input$thnB)))
  })
  output$plot_uji <- renderPlotly({
    d <- d_uji() |> mutate(nama = factor(bln[bulan], levels = bln), thn = factor(tahun))
    plot_ly(d, x = ~nama, y = ~kasus, color = ~thn, colors = c("#00529B", "#FF7A00"),
            type = "scatter", mode = "lines+markers") |>
      tema_plot() |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Kasus per bulan"),
             legend = list(title = list(text = "Tahun"), orientation = "h", y = -0.15))
  })
  output$uji2 <- renderTable({
    uji2()$ringkasan |>
      transmute(metode, statistik = round(statistik, 2),
                p_value = format(p_value, digits = 3, scientific = FALSE),
                signifikan = ifelse(signifikan, "Ya", "Tidak"), n)
  })
  output$uji2_ket <- renderText(uji2()$interpretasi)
  
  antar <- reactive({
    kasus_prov |>
      filter(tahun >= input$thn2[1], tahun <= input$thn2[2]) |>
      inner_join(prov_ref |> filter(cukup_untuk_prediksi) |> select(provinsi, pulau), by = "provinsi") |>
      group_by(provinsi, pulau) |>
      summarise(rata2 = mean(kasus), .groups = "drop") |>
      arrange(desc(rata2))
  })
  antar_h <- reactive({ aman(uji_beda(antar()$rata2, antar()$pulau)) })
  output$kes_antar <- renderUI({ kotak(jelaskan_antar(antar(), antar_h())) })
  output$antar <- renderPlotly({
    a <- antar(); req(nrow(a) > 0)
    plot_ly(a, x = ~rata2, y = ~reorder(provinsi, rata2), color = ~pulau, type = "bar", orientation = "h",
            colors = c("#00529B", "#FF7A00", "#3E6FA8", "#1E7A4C", "#B42318", "#8B5CF6")) |>
      tema_plot() |>
      layout(margin = list(l = 170, r = 10, t = 10, b = 40),
             xaxis = list(title = "Rata-rata kasus per bulan"), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.08))
  })
  output$antar_uji <- renderTable({
    antar_h()$ringkasan |>
      transmute(metode, statistik = round(statistik, 2),
                p_value = format(p_value, digits = 3, scientific = FALSE),
                signifikan = ifelse(signifikan, "Ya", "Tidak"), n_provinsi = n)
  })
  output$antar_ket <- renderText(antar_h()$interpretasi)
  
  # =============== Perkiraan Kasus ===============
  hasil <- eventReactive(input$hitung, {
    w <- input$wil3
    if (!is.null(cache_prediksi[[w]])) {
      r <- cache_prediksi[[w]]; r$mode <- "lengkap (6 metode, 5 jendela uji)"
      r$wilayah <- w
      return(r)
    }
    withProgress(message = "Menghitung perkiraan (mode cepat)...", value = 0.5, {
      r <- jalankan_prediksi(get_deret_wilayah(w), h = 12, n_fold = 3,
                             daftar = c("Seasonal Naive", "MA3", "MA12", "SES"))
      r$mode <- "cepat (4 metode, 3 jendela uji)"
      r$wilayah <- w
      r
    })
  })
  
  hasil_h <- reactive({
    r <- hasil(); req(r)
    r$ramalan <- head(r$ramalan, input$h)
    r
  })
  
  output$peringatan_pred <- renderUI({
    r <- hasil_h()
    akhir <- max(r$data$tanggal)
    usia <- as.integer(interval(floor_date(akhir, "month"), floor_date(Sys.Date(), "month")) %/% months(1))
    if (usia > 3) {
      peringatan("Perhatikan umur data.",
                 paste0("Perkiraan dihitung dari data terakhir yang tersedia (", NAMA_BULAN[month(akhir)], " ", year(akhir),
                        ", ", usia, " bulan lalu), sehingga bulan yang diperkirakan bisa sudah lewat. ",
                        "Gunakan untuk memahami pola, bukan sebagai angka kondisi saat ini."))
    }
  })
  
  output$kartu_pred <- renderUI({
    r <- hasil_h(); j <- jelaskan_prediksi(r)
    tema <- switch(j$keyakinan, "Tinggi" = "success", "Sedang" = "warning", "Rendah" = "danger", "secondary")
    akhir <- max(r$data$tanggal)
    stat_grid(tiga = TRUE,
              stat_card("Tingkat keyakinan", j$keyakinan,
                        if (is.na(j$smape)) "-" else paste0("Pada uji mundur, rata-rata meleset sekitar ", round(j$smape), "%."),
                        "circle-check", tema = tema),
              stat_card("Perkiraan tertinggi", j$puncak_bulan,
                        paste0("Sekitar ", fmt(j$puncak_nilai), " kasus (", fmt(j$puncak_bawah), "–", fmt(j$puncak_atas), ")"),
                        "arrow-trend-up"),
              stat_card("Dihitung dari data hingga", paste(bln[month(akhir)], year(akhir)),
                        paste("Mode hitung:", r$mode), "database")
    )
  })
  
  output$sub_pred <- renderText({
    r <- hasil_h()
    paste0("Perkiraan kasus DBD: ", r$wilayah, " (garis putus-putus dengan rentang kemungkinan 80%)")
  })
  output$sub_tab_pred <- renderText(paste("Rentang kemungkinan 80% untuk", input$h, "bulan ke depan"))
  
  output$plot_pred <- renderPlotly(plotly_perkiraan(hasil_h()))
  
  output$tab_ramalan <- renderUI({
    f <- hasil_h()$ramalan
    i <- which.max(f$prediksi)
    df <- transmute(f, Bulan = paste(NAMA_BULAN[month(tanggal)], year(tanggal)),
                    `Perkiraan kasus` = fmt(prediksi),
                    `Kemungkinan antara` = paste(fmt(bawah), "dan", fmt(atas)))
    tabel_html(df, mono_cols = c("Perkiraan kasus", "Kemungkinan antara"),
               baris_kelas = ifelse(seq_len(nrow(df)) == i, "sorot", ""))
  })
  
  output$model_info <- renderUI({
    r <- hasil_h()
    p(strong("Metode terpilih: "), r$metode_terbaik, ". Bulan terakhir yang dibuang karena belum lengkap: ",
      r$buang_akhir, ".")
  })
  
  eval_tampil <- reactive({
    hasil_h()$evaluasi |>
      transmute(Metode = metode,
                `Selisih rata-rata (MAE, kasus)` = fmt(MAE),
                `Selisih besar (RMSE, kasus)` = fmt(RMSE),
                `Rata-rata meleset (sMAPE, %)` = fmt_desimal(sMAPE, 1))
  })
  output$tab_eval <- renderUI(tabel_html(eval_tampil(), mono_cols = names(eval_tampil())[-1]))
  
  # --- Unduh Excel: perkiraan ---
  output$unduh_pred <- downloadHandler(
    filename = function() paste0("perkiraan-kasus-", slug(hasil_h()$wilayah), ".xlsx"),
    content = function(file) {
      r <- hasil_h(); j <- jelaskan_prediksi(r)
      akhir <- max(r$data$tanggal)
      ringkas <- tibble(
        Keterangan = c("Wilayah", "Tingkat keyakinan", "Rata-rata meleset pada uji mundur (%)",
                       "Perkiraan tertinggi", "Dihitung dari data hingga", "Mode hitung",
                       "Bulan terakhir yang dibuang", "Diunduh pada"),
        Nilai = c(r$wilayah, j$keyakinan, if (is.na(j$smape)) "-" else as.character(round(j$smape, 1)),
                  paste0(j$puncak_bulan, " (sekitar ", fmt(j$puncak_nilai), " kasus)"),
                  paste(NAMA_BULAN[month(akhir)], year(akhir)), r$mode, as.character(r$buang_akhir),
                  format(Sys.Date(), "%d-%m-%Y")))
      perkiraan <- r$ramalan |>
        transmute(Bulan = paste(NAMA_BULAN[month(tanggal)], year(tanggal)),
                  `Perkiraan kasus` = round(prediksi), `Batas bawah (80%)` = round(bawah),
                  `Batas atas (80%)` = round(atas))
      ketepatan <- r$evaluasi |>
        transmute(Metode = metode, `Selisih rata-rata (MAE)` = round(MAE), `Selisih besar (RMSE)` = round(RMSE),
                  `Rata-rata meleset (sMAPE, %)` = round(sMAPE, 1))
      cat_umum <- c("Perkiraan hanya petunjuk arah, bukan kepastian jumlah kasus.",
                    "Rentang kemungkinan 80%: sekitar 8 dari 10 kali kasus sebenarnya diharapkan berada di antara dua batas.",
                    "Sumber data: OpenDengue (WHO SEARO), 2015 sampai 2024.")
      tulis_excel(file,
                  lembar = list("Ringkasan" = lembar_xl(ringkas, cat_umum),
                                "Perkiraan" = lembar_xl(perkiraan, cat_umum),
                                "Ketepatan Model" = lembar_xl(ketepatan,
                                                              "Setiap metode diuji dengan menebak bulan-bulan yang jawabannya sudah diketahui (uji mundur).",
                                                              "Makin kecil nilainya makin tepat.")),
                  judul = paste("Perkiraan Kasus DBD -", r$wilayah))
    })
  
  # =============== Informasi Dataset ===============
  output$meta_tab <- renderUI({
    tabel_html(meta |> rename(Keterangan = kunci, Nilai = nilai))
  })
  
  output$pratinjau <- renderDT({
    datatable(data_pratinjau, rownames = FALSE, filter = "top",
              options = list(pageLength = 10, scrollX = TRUE))
  })
  
  kelengkapan_tbl <- reactive({
    prov_ref |>
      transmute(Provinsi = provinsi, Pulau = pulau, Mulai = format(mulai, "%Y-%m"), Akhir = format(akhir, "%Y-%m"),
                `Bulan tersedia` = n_bulan_ada, `Bulan hilang` = n_bulan_hilang, `Bulan nol` = n_nol,
                `Layak diperkirakan` = ifelse(cukup_untuk_prediksi, "Ya", "Tidak"))
  })
  output$kelengkapan <- renderDT({
    datatable(kelengkapan_tbl(), rownames = FALSE, filter = "top", options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$unduh_data <- downloadHandler(
    filename = function() "data-dbd-bersih.xlsx",
    content = function(file) {
      tulis_excel(file,
                  lembar = list(
                    "Data Bulanan" = lembar_xl(data_pratinjau,
                                               "Data bulanan kasus dengue yang dilaporkan (sudah dibersihkan). Nasional dan 38 provinsi.",
                                               "Sumber data: OpenDengue (WHO SEARO), 2015 sampai 2024."),
                    "Kelengkapan" = lembar_xl(kelengkapan_tbl(),
                                              "Bulan hilang = bulan yang tidak tercatat. Bulan nol = bulan dengan nilai 0.",
                                              "Layak diperkirakan bila tersedia minimal 48 bulan.")),
                  judul = "Data DBD Bersih")
    })
}

shinyApp(ui, server)