required_packages <- c(
  "dplyr", "ggplot2", "readr", "stringr", "tidyr", "knitr",
  "broom", "scales", "sf", "leaflet", "tibble", "shiny", "bslib"
)

missing_packages <- setdiff(required_packages, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  stop(
    "Paket R berikut belum tersedia: ",
    paste(missing_packages, collapse = ", "),
    ". Install dulu agar laporan dan aplikasi dapat berjalan."
  )
}

invisible(lapply(required_packages, library, character.only = TRUE))
options(scipen = 999)

numeric_vars <- c(
  "pdrb_perkapita", "kemiskinan", "pengangguran", "ipm",
  "harapan_hidup", "rata_lama_sekolah", "akses_internet",
  "jalan_baik", "air_bersih"
)

variable_labels <- c(
  pdrb_perkapita = "PDRB per kapita",
  kemiskinan = "Tingkat kemiskinan",
  pengangguran = "Tingkat pengangguran",
  ipm = "IPM",
  harapan_hidup = "Harapan hidup",
  rata_lama_sekolah = "Rata-rata lama sekolah",
  akses_internet = "Akses internet",
  jalan_baik = "Kondisi jalan baik",
  air_bersih = "Akses air bersih"
)

variable_units <- c(
  pdrb_perkapita = "rupiah",
  kemiskinan = "persen",
  pengangguran = "persen",
  ipm = "indeks",
  harapan_hidup = "tahun",
  rata_lama_sekolah = "tahun",
  akses_internet = "persen",
  jalan_baik = "persen",
  air_bersih = "persen"
)

variable_explain <- c(
  pdrb_perkapita = "Menggambarkan rata-rata output ekonomi per penduduk. Nilai tinggi tidak otomatis berarti kesejahteraan merata.",
  kemiskinan = "Menggambarkan tekanan ekonomi rumah tangga. Nilai tinggi berpotensi menekan pendidikan, kesehatan, dan IPM.",
  pengangguran = "Menggambarkan penduduk angkatan kerja yang belum terserap. Nilai tinggi dapat melemahkan pendapatan rumah tangga.",
  ipm = "Indeks Pembangunan Manusia. Merangkum dimensi kesehatan, pendidikan, dan standar hidup.",
  harapan_hidup = "Indikator kesehatan penduduk. Nilai tinggi biasanya berkaitan dengan layanan kesehatan dan kualitas hidup.",
  rata_lama_sekolah = "Indikator capaian pendidikan. Nilai tinggi menunjukkan akses dan keberlanjutan pendidikan yang lebih baik.",
  akses_internet = "Indikator konektivitas digital. Penting untuk pendidikan, informasi, layanan publik, dan ekonomi digital.",
  jalan_baik = "Indikator kualitas infrastruktur transportasi. Jalan baik mendukung mobilitas, logistik, dan akses layanan.",
  air_bersih = "Indikator layanan dasar. Akses air bersih berkaitan dengan kesehatan dan kualitas hidup."
)

fmt_num <- function(x, digits = 2) {
  format(round(x, digits), big.mark = ".", decimal.mark = ",", nsmall = digits)
}

fmt_p <- function(x) {
  ifelse(is.na(x), NA_character_, ifelse(x < 0.001, "<0,001", fmt_num(x, 3)))
}

normalisasi_provinsi <- function(x) {
  x <- stringr::str_to_upper(stringr::str_squish(as.character(x)))
  x <- stringr::str_replace_all(x, "^PROVINSI\\s+", "")
  dplyr::case_when(
    x %in% c("DAERAH ISTIMEWA YOGYAKARTA", "D I YOGYAKARTA", "D.I. YOGYAKARTA", "YOGYAKARTA") ~ "DI YOGYAKARTA",
    x %in% c("JAKARTA RAYA", "DKI JAKARTA RAYA", "DAERAH KHUSUS IBUKOTA JAKARTA") ~ "DKI JAKARTA",
    x %in% c("BANGKA BELITUNG", "KEP. BANGKA BELITUNG", "KEP BANGKA BELITUNG") ~ "KEPULAUAN BANGKA BELITUNG",
    x %in% c("RIAU ISLANDS", "KEP. RIAU", "KEP RIAU") ~ "KEPULAUAN RIAU",
    x %in% c("WEST PAPUA", "IRIAN JAYA BARAT") ~ "PAPUA BARAT",
    x %in% c("SOUTH PAPUA") ~ "PAPUA SELATAN",
    x %in% c("CENTRAL PAPUA") ~ "PAPUA TENGAH",
    x %in% c("HIGHLAND PAPUA", "PAPUA HIGHLANDS") ~ "PAPUA PEGUNUNGAN",
    x %in% c("SOUTHWEST PAPUA", "SOUTH WEST PAPUA") ~ "PAPUA BARAT DAYA",
    TRUE ~ x
  )
}

read_development_data <- function(data_path) {
  raw_data <- readr::read_csv(data_path, show_col_types = FALSE)
  required_cols <- c("wilayah", "provinsi", "tahun", numeric_vars, "catatan_data")
  missing_cols <- setdiff(required_cols, names(raw_data))
  if (length(missing_cols) > 0) {
    stop("Kolom berikut tidak ditemukan di dataset: ", paste(missing_cols, collapse = ", "))
  }

  data <- raw_data %>%
    mutate(
      wilayah = stringr::str_squish(as.character(wilayah)),
      provinsi = stringr::str_squish(as.character(provinsi)),
      tahun = as.integer(tahun),
      catatan_data = stringr::str_squish(as.character(catatan_data)),
      across(all_of(numeric_vars), ~ suppressWarnings(as.numeric(.x))),
      prov_key = normalisasi_provinsi(provinsi)
    )

  missing_report <- data %>%
    summarise(across(everything(), ~ sum(is.na(.x)))) %>%
    tidyr::pivot_longer(everything(), names_to = "variabel", values_to = "jumlah_missing") %>%
    arrange(desc(jumlah_missing))

  data_imputed <- data
  for (v in numeric_vars) {
    median_value <- median(data_imputed[[v]], na.rm = TRUE)
    data_imputed[[v]][is.na(data_imputed[[v]])] <- median_value
  }

  data_imputed
}

detect_outliers_iqr <- function(data, vars = numeric_vars) {
  outlier_flags <- data.frame(row_id = seq_len(nrow(data)))
  thresholds <- lapply(vars, function(v) {
    x <- data[[v]]
    q1 <- as.numeric(quantile(x, 0.25, na.rm = TRUE))
    q3 <- as.numeric(quantile(x, 0.75, na.rm = TRUE))
    iqr_value <- q3 - q1
    lower <- q1 - 1.5 * iqr_value
    upper <- q3 + 1.5 * iqr_value
    outlier_flags[[paste0("outlier_", v)]] <<- !is.na(x) & (x < lower | x > upper)
    data.frame(variabel = v, q1 = q1, q3 = q3, iqr = iqr_value, batas_bawah = lower, batas_atas = upper)
  })

  list(
    flags = outlier_flags,
    thresholds = dplyr::bind_rows(thresholds)
  )
}

prepare_analysis_data <- function(data_path) {
  raw_data <- readr::read_csv(data_path, show_col_types = FALSE)
  data <- read_development_data(data_path)
  out <- detect_outliers_iqr(data, numeric_vars)

  data <- data %>%
    mutate(row_id = row_number()) %>%
    left_join(out$flags, by = "row_id") %>%
    mutate(
      jumlah_outlier_iqr = rowSums(across(starts_with("outlier_")), na.rm = TRUE),
      status_outlier_iqr = ifelse(jumlah_outlier_iqr > 0, "Outlier IQR", "Normal IQR"),
      status_missing_dataset = ifelse(stringr::str_detect(stringr::str_to_lower(catatan_data), "missing"), "Ada missing pada data awal", "Tidak ditandai missing"),
      status_outlier_dataset = ifelse(stringr::str_detect(stringr::str_to_lower(catatan_data), "outlier"), "Ditandai outlier pada dataset", "Tidak ditandai outlier")
    )

  missing_report <- raw_data %>%
    summarise(across(everything(), ~ sum(is.na(.x)))) %>%
    tidyr::pivot_longer(everything(), names_to = "variabel", values_to = "jumlah_missing") %>%
    arrange(desc(jumlah_missing))

  list(
    raw = raw_data,
    clean = data,
    missing_report = missing_report,
    outlier_thresholds = out$thresholds
  )
}

province_summary <- function(data) {
  data %>%
    group_by(provinsi, prov_key) %>%
    summarise(
      n_wilayah = n(),
      tahun_min = min(tahun, na.rm = TRUE),
      tahun_max = max(tahun, na.rm = TRUE),
      across(all_of(numeric_vars), ~ mean(.x, na.rm = TRUE)),
      jumlah_outlier_iqr = sum(jumlah_outlier_iqr > 0, na.rm = TRUE),
      proporsi_outlier_iqr = 100 * mean(jumlah_outlier_iqr > 0, na.rm = TRUE),
      .groups = "drop"
    )
}

load_indonesia_map <- function(map_path) {
  s2_initial <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_initial)), add = TRUE)

  peta <- suppressMessages(suppressWarnings(
    sf::st_read(map_path, quiet = TRUE) %>%
      sf::st_make_valid() %>%
      mutate(
        provinsi_peta = as.character(PROVINSI),
        prov_key = normalisasi_provinsi(provinsi_peta)
      ) %>%
      group_by(prov_key) %>%
      summarise(provinsi_peta = first(provinsi_peta), geometry = sf::st_union(geometry), .groups = "drop") %>%
      sf::st_transform(4326)
  ))

  peta
}

correlation_tests <- function(data, target = "ipm", vars = numeric_vars) {
  vars <- setdiff(vars, target)
  dplyr::bind_rows(lapply(vars, function(v) {
    x <- data[[target]]
    y <- data[[v]]
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 3 || sd(x[ok]) == 0 || sd(y[ok]) == 0) {
      return(data.frame(variabel = v, r = NA_real_, p_value = NA_real_, conf_low = NA_real_, conf_high = NA_real_))
    }
    test <- cor.test(x[ok], y[ok], method = "pearson")
    data.frame(
      variabel = v,
      r = unname(test$estimate),
      p_value = test$p.value,
      conf_low = test$conf.int[1],
      conf_high = test$conf.int[2]
    )
  })) %>%
    mutate(
      label = variable_labels[variabel],
      arah = case_when(r > 0 ~ "positif", r < 0 ~ "negatif", TRUE ~ "netral"),
      kekuatan = case_when(
        abs(r) >= 0.70 ~ "sangat kuat",
        abs(r) >= 0.50 ~ "kuat",
        abs(r) >= 0.30 ~ "sedang",
        abs(r) >= 0.10 ~ "lemah",
        TRUE ~ "sangat lemah"
      ),
      signifikan = ifelse(!is.na(p_value) & p_value < 0.05, "signifikan", "tidak signifikan")
    ) %>%
    arrange(desc(abs(r)))
}

probability_summary <- function(data) {
  tibble::tibble(
    kejadian = c(
      "Kemiskinan di atas rata-rata",
      "IPM di atas rata-rata",
      "Pengangguran di atas rata-rata",
      "Akses internet di bawah rata-rata",
      "Air bersih di bawah rata-rata",
      "Jalan baik di bawah rata-rata"
    ),
    probabilitas = c(
      mean(data$kemiskinan > mean(data$kemiskinan, na.rm = TRUE), na.rm = TRUE),
      mean(data$ipm > mean(data$ipm, na.rm = TRUE), na.rm = TRUE),
      mean(data$pengangguran > mean(data$pengangguran, na.rm = TRUE), na.rm = TRUE),
      mean(data$akses_internet < mean(data$akses_internet, na.rm = TRUE), na.rm = TRUE),
      mean(data$air_bersih < mean(data$air_bersih, na.rm = TRUE), na.rm = TRUE),
      mean(data$jalan_baik < mean(data$jalan_baik, na.rm = TRUE), na.rm = TRUE)
    )
  ) %>%
    mutate(persen = 100 * probabilitas)
}

fit_ipm_model <- function(data) {
  model_data <- data %>% mutate(log_pdrb_perkapita = log1p(pdrb_perkapita))
  lm(
    ipm ~ log_pdrb_perkapita + kemiskinan + pengangguran +
      harapan_hidup + rata_lama_sekolah + akses_internet +
      jalan_baik + air_bersih,
    data = model_data
  )
}

make_numeric_palette <- function(var) {
  switch(
    var,
    pdrb_perkapita = c("#F7FCF5", "#A1D99B", "#31A354", "#005A32"),
    kemiskinan = c("#FFF5F0", "#FC9272", "#DE2D26", "#67000D"),
    pengangguran = c("#FFFBEB", "#FCD34D", "#F97316", "#7C2D12"),
    ipm = c("#F7FBFF", "#9ECAE1", "#3182BD", "#08306B"),
    harapan_hidup = c("#F7FCFD", "#A6BDDB", "#3690C0", "#034E7B"),
    rata_lama_sekolah = c("#F2F0F7", "#BCBDDC", "#756BB1", "#3F007D"),
    akses_internet = c("#F7F4F9", "#C994C7", "#DD1C77", "#980043"),
    jalan_baik = c("#FFFFCC", "#A1DAB4", "#41B6C4", "#225EA8"),
    air_bersih = c("#F7FCFD", "#BFD3E6", "#8C96C6", "#88419D"),
    c("#F7F7F7", "#CCCCCC", "#636363", "#252525")
  )
}

