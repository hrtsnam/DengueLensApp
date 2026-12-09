# Ekspor hasil analisis ke Excel (.xlsx) dengan tabel yang sudah diformat rapi.
# Membutuhkan paket openxlsx: install.packages("openxlsx")

library(openxlsx)

# Satu lembar = daftar berisi data (data frame) dan catatan (teks di bawah tabel)
lembar_xl <- function(data, ...) list(data = as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE),
                                      catatan = c(...))

slug <- function(x) gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", tolower(x)))

# Warna sel otomatis untuk kolom bernama Fase*, Status*, atau Tingkat keyakinan
.aturan_warna <- function(nama_kolom) {
  merah  <- c(bg = "#FDE4E1", font = "#9B1C1C")
  oranye <- c(bg = "#FFE8D6", font = "#9A4A00")
  hijau  <- c(bg = "#DDF3E6", font = "#1F6B45")
  if (grepl("^Fase", nama_kolom)) {
    return(list(list("Musim tinggi", merah), list("Persiapan", oranye), list("Di luar musim", hijau)))
  }
  if (grepl("^Status", nama_kolom)) {
    return(list(list("Siaga", merah), list("Waspada", oranye), list("Normal", hijau)))
  }
  if (grepl("^Tingkat keyakinan", nama_kolom)) {
    return(list(list("Rendah", merah), list("Sedang", oranye), list("Tinggi", hijau)))
  }
  NULL
}

tulis_excel <- function(file, lembar, judul, subjudul = NULL) {
  wb <- createWorkbook(creator = "DengueLens", title = judul)
  gaya_judul <- createStyle(fontSize = 16, textDecoration = "bold", fontColour = "#00529B")
  gaya_sub   <- createStyle(fontSize = 10, fontColour = "#6B7280")
  gaya_cat   <- createStyle(fontSize = 9, fontColour = "#6B7280", textDecoration = "italic")
  gaya_teks  <- createStyle(valign = "top", wrapText = TRUE)
  if (is.null(subjudul)) subjudul <- paste("Dibuat oleh DengueLens pada", format(Sys.Date(), "%d-%m-%Y"))

  for (nama in names(lembar)) {
    df  <- lembar[[nama]]$data
    cat <- lembar[[nama]]$catatan
    n   <- nrow(df)
    baris <- if (n > 0) 5:(4 + n) else integer(0)

    addWorksheet(wb, nama, gridLines = FALSE, tabColour = "#00529B")
    writeData(wb, nama, paste(judul, "-", nama), startRow = 1, startCol = 1)
    addStyle(wb, nama, gaya_judul, rows = 1, cols = 1)
    writeData(wb, nama, subjudul, startRow = 2, startCol = 1)
    addStyle(wb, nama, gaya_sub, rows = 2, cols = 1)

    writeDataTable(wb, nama, df, startRow = 4, startCol = 1,
                   tableStyle = "TableStyleMedium2", withFilter = n > 15, bandedRows = TRUE)

    if (n > 0) {
      for (j in seq_along(df)) {
        kol <- df[[j]]
        if (is.numeric(kol)) {
          fmt <- if (grepl("tahun", names(df)[j], ignore.case = TRUE)) "0"
                 else if (all(is.na(kol) | kol == round(kol))) "#,##0" else "#,##0.00"
          addStyle(wb, nama, createStyle(numFmt = fmt, halign = "right", valign = "top"),
                   rows = baris, cols = j, gridExpand = TRUE, stack = TRUE)
        } else {
          addStyle(wb, nama, gaya_teks, rows = baris, cols = j, gridExpand = TRUE, stack = TRUE)
        }

        aturan <- .aturan_warna(names(df)[j])
        for (a in aturan) {
          conditionalFormatting(wb, nama, cols = j, rows = baris, rule = a[[1]], type = "contains",
                                style = createStyle(bgFill = a[[2]][["bg"]], fontColour = a[[2]][["font"]]))
        }
      }
    }

    lebar <- vapply(seq_along(df), function(j) {
      isi <- as.character(df[[j]]); isi[is.na(isi)] <- ""
      w <- max(c(nchar(names(df)[j]), nchar(isi))) + 3
      min(max(w, 12), 60)
    }, numeric(1))
    setColWidths(wb, nama, cols = seq_along(df), widths = lebar)
    freezePane(wb, nama, firstActiveRow = 5)

    if (length(cat) > 0) {
      awal <- 4 + n + 3
      for (i in seq_along(cat)) {
        writeData(wb, nama, cat[i], startRow = awal + i - 1, startCol = 1)
        addStyle(wb, nama, gaya_cat, rows = awal + i - 1, cols = 1)
      }
    }
  }
  saveWorkbook(wb, file, overwrite = TRUE)
}
