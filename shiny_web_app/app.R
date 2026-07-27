app_root <- normalizePath(file.path(getwd(), ".."), winslash = "/", mustWork = FALSE)
if (!file.exists(file.path(app_root, "script", "analisis_pembangunan_wilayah.R"))) {
  app_root <- normalizePath("C:/Users/LENOVO/Downloads/probstat_J0403251052", winslash = "/", mustWork = TRUE)
}

source(file.path(app_root, "script", "analisis_pembangunan_wilayah.R"), encoding = "UTF-8")

data_path <- file.path(app_root, "dataset", "pembangunan_wilayah_missing_outlier.csv")
map_path <- file.path(app_root, "dataset", "peta_indonesia_38_provinsi.geojson")

analysis <- prepare_analysis_data(data_path)
data_clean <- analysis$clean
missing_report <- analysis$missing_report
outlier_thresholds <- analysis$outlier_thresholds
indo_map <- load_indonesia_map(map_path)

indicator_choices <- setNames(numeric_vars, variable_labels[numeric_vars])
map_choices <- c(indicator_choices, "Jumlah observasi" = "n_wilayah", "Proporsi outlier IQR" = "proporsi_outlier_iqr")

metric_card <- function(title, value, note = NULL) {
  div(
    class = "metric-card",
    div(class = "metric-title", title),
    div(class = "metric-value", value),
    if (!is.null(note)) div(class = "metric-note", note)
  )
}

make_leaflet_map <- function(summary_data, var) {
  map_data <- indo_map %>% left_join(summary_data, by = "prov_key")
  fill_values <- map_data[[var]]
  pal <- leaflet::colorNumeric(make_numeric_palette(var), domain = fill_values, na.color = "#E5E7EB")

  popup <- paste0(
    "<b>", map_data$provinsi_peta, "</b><br/>",
    "Indikator: ", ifelse(var %in% names(variable_labels), variable_labels[[var]], var), "<br/>",
    "Nilai: ", ifelse(is.na(map_data[[var]]), "Tidak ada data", fmt_num(map_data[[var]], 2)), "<br/>",
    "Jumlah observasi: ", ifelse(is.na(map_data$n_wilayah), "Tidak ada data", map_data$n_wilayah)
  )

  leaflet::leaflet(map_data) %>%
    leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) %>%
    leaflet::addPolygons(
      fillColor = pal(fill_values),
      fillOpacity = 0.83,
      color = "white",
      weight = 0.7,
      popup = popup,
      highlightOptions = leaflet::highlightOptions(weight = 2, color = "#111827", bringToFront = TRUE)
    ) %>%
    leaflet::addLegend(
      pal = pal,
      values = map_data[[var]],
      title = ifelse(var %in% names(variable_labels), variable_labels[[var]], var),
      opacity = 0.85
    )
}

ui <- shiny::fluidPage(
  theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(
    tags$title("Dashboard Pembangunan Wilayah"),
    tags$style(HTML("
      body { background:#F6F8FB; }
      .app-title { padding:18px 22px; background:#0F172A; color:white; border-radius:10px; margin:16px 0; }
      .app-title h1 { margin:0; font-weight:800; font-size:28px; }
      .app-title p { margin:6px 0 0 0; color:#CBD5E1; }
      .side-panel { background:white; border:1px solid #E5E7EB; border-radius:10px; padding:16px; position:sticky; top:12px; }
      .content-panel { background:white; border:1px solid #E5E7EB; border-radius:10px; padding:18px; margin-bottom:16px; }
      .metric-grid { display:grid; grid-template-columns:repeat(4, minmax(0,1fr)); gap:12px; margin-bottom:16px; }
      .metric-card { background:#FFFFFF; border:1px solid #E5E7EB; border-radius:10px; padding:14px; box-shadow:0 1px 2px rgba(15,23,42,.05); }
      .metric-title { color:#64748B; font-size:12px; text-transform:uppercase; font-weight:700; letter-spacing:.04em; }
      .metric-value { color:#0F172A; font-size:26px; font-weight:800; margin-top:4px; }
      .metric-note { color:#64748B; font-size:12px; margin-top:4px; }
      .explain { background:#F8FAFC; border-left:4px solid #2563EB; padding:12px 14px; border-radius:8px; color:#334155; }
      .tab-content { padding-top:16px; }
      table { font-size:13px; }
    "))
  ),
  div(
    class = "app-title",
    h1("Dashboard Analisis Pembangunan Wilayah Indonesia"),
    p("Eksplorasi data, peta Leaflet, missing value, outlier, probabilitas, korelasi, dan regresi IPM.")
  ),
  shiny::fluidRow(
    shiny::column(
      width = 3,
      div(
        class = "side-panel",
        h4("Filter Analisis"),
        shiny::selectInput(
          "provinsi",
          "Provinsi",
          choices = sort(unique(data_clean$provinsi)),
          selected = sort(unique(data_clean$provinsi)),
          multiple = TRUE
        ),
        shiny::sliderInput(
          "tahun",
          "Rentang tahun",
          min = min(data_clean$tahun, na.rm = TRUE),
          max = max(data_clean$tahun, na.rm = TRUE),
          value = range(data_clean$tahun, na.rm = TRUE),
          step = 1,
          sep = ""
        ),
        shiny::selectInput("indikator", "Indikator utama", choices = indicator_choices, selected = "ipm"),
        shiny::selectInput("map_var", "Indikator peta", choices = map_choices, selected = "ipm"),
        shiny::selectInput("xvar", "Variabel X scatter", choices = indicator_choices, selected = "kemiskinan"),
        shiny::selectInput("yvar", "Variabel Y scatter", choices = indicator_choices, selected = "ipm"),
        shiny::sliderInput("n_rows", "Jumlah baris tabel", min = 10, max = 200, value = 30, step = 10),
        shiny::downloadButton("download_filtered", "Unduh data terfilter", class = "btn-primary")
      )
    ),
    shiny::column(
      width = 9,
      shiny::tabsetPanel(
        shiny::tabPanel(
          "Ringkasan",
          div(class = "content-panel", shiny::uiOutput("metric_cards")),
          div(class = "content-panel", shiny::plotOutput("trend_plot", height = 360)),
          div(class = "content-panel explain", shiny::htmlOutput("summary_text"))
        ),
        shiny::tabPanel(
          "Visual Data",
          div(class = "content-panel", shiny::plotOutput("dist_plot", height = 360)),
          div(class = "content-panel", shiny::plotOutput("box_plot", height = 360)),
          div(class = "content-panel", shiny::plotOutput("province_rank_plot", height = 440)),
          div(class = "content-panel explain", shiny::htmlOutput("visual_text"))
        ),
        shiny::tabPanel(
          "Peta Leaflet",
          div(class = "content-panel", leaflet::leafletOutput("main_map", height = 650)),
          div(class = "content-panel explain", shiny::htmlOutput("map_text")),
          div(class = "content-panel", shiny::tableOutput("province_summary_table"))
        ),
        shiny::tabPanel(
          "Korelasi",
          div(class = "content-panel", shiny::plotOutput("cor_heatmap", height = 620)),
          div(class = "content-panel", shiny::plotOutput("scatter_plot", height = 460)),
          div(class = "content-panel", shiny::tableOutput("cor_table")),
          div(class = "content-panel explain", shiny::htmlOutput("cor_text"))
        ),
        shiny::tabPanel(
          "Regresi IPM",
          div(class = "content-panel", shiny::plotOutput("coef_plot", height = 420)),
          div(class = "content-panel", shiny::tableOutput("reg_table")),
          div(class = "content-panel", shiny::plotOutput("resid_plot", height = 360)),
          div(class = "content-panel explain", shiny::htmlOutput("reg_text"))
        ),
        shiny::tabPanel(
          "Missing & Outlier",
          div(class = "content-panel", shiny::plotOutput("missing_plot", height = 360)),
          div(class = "content-panel", shiny::plotOutput("outlier_plot", height = 420)),
          div(class = "content-panel", leaflet::leafletOutput("risk_map", height = 600)),
          div(class = "content-panel", shiny::tableOutput("outlier_table")),
          div(class = "content-panel explain", shiny::htmlOutput("outlier_text"))
        ),
        shiny::tabPanel(
          "Data",
          div(class = "content-panel", shiny::tableOutput("data_table"))
        ),
        shiny::tabPanel(
          "Metodologi",
          div(
            class = "content-panel",
            h3("Metodologi"),
            tags$ol(
              tags$li("Data dibersihkan dengan konversi tipe numerik dan imputasi median untuk missing value."),
              tags$li("Outlier dihitung dengan metode IQR pada setiap variabel numerik."),
              tags$li("Peta dibuat pada level provinsi dengan agregasi rata-rata dari wilayah/kabupaten/kota."),
              tags$li("Korelasi menggunakan Pearson correlation dan uji signifikansi."),
              tags$li("Regresi linear berganda digunakan untuk membaca faktor yang berkaitan dengan IPM."),
              tags$li("Interpretasi sebab-akibat ditulis hati-hati karena korelasi tidak membuktikan kausalitas mutlak.")
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- shiny::reactive({
    prov <- input$provinsi
    if (is.null(prov) || length(prov) == 0) prov <- unique(data_clean$provinsi)
    data_clean %>%
      filter(
        provinsi %in% prov,
        tahun >= input$tahun[1],
        tahun <= input$tahun[2]
      )
  })

  filtered_prov <- shiny::reactive({
    province_summary(filtered_data())
  })

  output$metric_cards <- shiny::renderUI({
    d <- filtered_data()
    shiny::req(nrow(d) > 0)
    div(
      class = "metric-grid",
      metric_card("Observasi", fmt_num(nrow(d), 0), "Jumlah baris setelah filter"),
      metric_card("Provinsi", fmt_num(dplyr::n_distinct(d$provinsi), 0), "Cakupan provinsi"),
      metric_card("Rata-rata IPM", fmt_num(mean(d$ipm, na.rm = TRUE), 2), "Kualitas pembangunan manusia"),
      metric_card("Outlier IQR", fmt_num(sum(d$jumlah_outlier_iqr > 0), 0), "Baris dengan minimal satu outlier")
    )
  })

  output$summary_text <- shiny::renderUI({
    d <- filtered_data()
    shiny::HTML(paste0(
      "<b>Ringkasan kritis.</b> Data terfilter memuat ", nrow(d), " observasi. ",
      "Rata-rata IPM adalah ", fmt_num(mean(d$ipm, na.rm = TRUE), 2),
      ", rata-rata kemiskinan ", fmt_num(mean(d$kemiskinan, na.rm = TRUE), 2), "%, dan rata-rata pengangguran ",
      fmt_num(mean(d$pengangguran, na.rm = TRUE), 2), "%. ",
      "Jika IPM rendah muncul bersamaan dengan kemiskinan tinggi, akses air bersih rendah, atau jalan baik rendah, ",
      "maka masalahnya cenderung struktural, bukan sekadar fluktuasi angka."
    ))
  })

  output$trend_plot <- shiny::renderPlot({
    d <- filtered_data()
    shiny::req(nrow(d) > 0)
    var <- input$indikator
    d %>%
      group_by(tahun) %>%
      summarise(nilai = mean(.data[[var]], na.rm = TRUE), .groups = "drop") %>%
      ggplot(aes(x = tahun, y = nilai)) +
      geom_line(color = "#2563EB", linewidth = 1) +
      geom_point(color = "#2563EB", size = 2.8) +
      scale_x_continuous(breaks = sort(unique(d$tahun))) +
      labs(
        title = paste("Tren Rata-Rata", label_var(var)),
        subtitle = "Tren dihitung dari data yang lolos filter provinsi dan tahun.",
        x = "Tahun",
        y = label_var(var)
      )
  })

  output$dist_plot <- shiny::renderPlot({
    d <- filtered_data()
    var <- input$indikator
    ggplot(d, aes(x = .data[[var]])) +
      geom_histogram(bins = 32, fill = "#2F5D62", color = "white") +
      geom_vline(xintercept = median(d[[var]], na.rm = TRUE), color = "#B00020", linetype = "dashed", linewidth = 1) +
      labs(
        title = paste("Distribusi", label_var(var)),
        subtitle = "Garis merah menunjukkan median. Distribusi miring menandakan ketimpangan atau outlier.",
        x = label_var(var),
        y = "Jumlah wilayah"
      )
  })

  output$box_plot <- shiny::renderPlot({
    d <- filtered_data()
    var <- input$indikator
    ggplot(d, aes(x = factor(tahun), y = .data[[var]], fill = factor(tahun))) +
      geom_boxplot(alpha = 0.8, outlier.color = "#B00020") +
      labs(
        title = paste("Boxplot", label_var(var), "per Tahun"),
        subtitle = "Boxplot memperlihatkan median, IQR, dan outlier setiap tahun.",
        x = "Tahun",
        y = label_var(var)
      ) +
      theme(legend.position = "none")
  })

  output$province_rank_plot <- shiny::renderPlot({
    p <- filtered_prov()
    var <- input$indikator
    top_bottom <- bind_rows(
      p %>% arrange(desc(.data[[var]])) %>% slice_head(n = 10) %>% mutate(grup = "Tertinggi"),
      p %>% arrange(.data[[var]]) %>% slice_head(n = 10) %>% mutate(grup = "Terendah")
    )
    ggplot(top_bottom, aes(x = reorder(provinsi, .data[[var]]), y = .data[[var]], fill = grup)) +
      geom_col(width = 0.72) +
      coord_flip() +
      scale_fill_manual(values = c("Tertinggi" = "#2166AC", "Terendah" = "#B2182B")) +
      labs(
        title = paste("Provinsi dengan", label_var(var), "Tertinggi dan Terendah"),
        subtitle = "Ranking berbasis rata-rata provinsi dari data yang terfilter.",
        x = NULL,
        y = label_var(var),
        fill = NULL
      )
  })

  output$visual_text <- shiny::renderUI({
    var <- input$indikator
    shiny::HTML(paste0(
      "<b>Keterangan indikator.</b> ", variable_explain[[var]], " ",
      "Gunakan histogram untuk membaca bentuk distribusi, boxplot untuk melihat outlier, ",
      "dan ranking provinsi untuk menentukan wilayah prioritas."
    ))
  })

  output$main_map <- leaflet::renderLeaflet({
    make_leaflet_map(filtered_prov(), input$map_var)
  })

  output$map_text <- shiny::renderUI({
    var <- input$map_var
    label <- ifelse(var %in% names(variable_labels), variable_labels[[var]], var)
    shiny::HTML(paste0(
      "<b>Keterangan peta.</b> Peta menampilkan ", label, " pada level provinsi. ",
      "Klik provinsi untuk melihat nilai rata-rata dan jumlah observasi. Warna lebih pekat berarti nilai indikator lebih tinggi. ",
      "Untuk indikator seperti kemiskinan dan pengangguran, nilai tinggi adalah sinyal risiko. Untuk IPM, jalan baik, air bersih, dan akses internet, nilai tinggi umumnya sinyal kondisi lebih baik."
    ))
  })

  output$province_summary_table <- shiny::renderTable({
    filtered_prov() %>%
      select(provinsi, n_wilayah, tahun_min, tahun_max, all_of(numeric_vars), proporsi_outlier_iqr) %>%
      mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
      arrange(provinsi)
  })

  output$cor_heatmap <- shiny::renderPlot({
    d <- filtered_data()
    cm <- cor(d %>% select(all_of(numeric_vars)), use = "pairwise.complete.obs")
    cl <- as.data.frame(as.table(cm)) %>%
      mutate(
        Var1 = variable_labels[as.character(Var1)],
        Var2 = variable_labels[as.character(Var2)]
      )
    ggplot(cl, aes(x = Var1, y = Var2, fill = Freq)) +
      geom_tile(color = "white", linewidth = 0.3) +
      geom_text(aes(label = round(Freq, 2)), size = 3) +
      scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC", midpoint = 0, limits = c(-1, 1)) +
      coord_equal() +
      labs(
        title = "Heatmap Korelasi Antar Indikator",
        subtitle = "Biru positif, merah negatif. Semakin pekat semakin kuat.",
        x = NULL,
        y = NULL,
        fill = "r"
      ) +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$scatter_plot <- shiny::renderPlot({
    d <- filtered_data()
    x <- input$xvar
    y <- input$yvar
    ggplot(d, aes(x = .data[[x]], y = .data[[y]])) +
      geom_point(alpha = 0.45, color = "#1F766E") +
      geom_smooth(method = "lm", se = TRUE, color = "#111827", linewidth = 0.8) +
      labs(
        title = paste(label_var(x), "vs", label_var(y)),
        subtitle = "Garis hitam menunjukkan tren linear.",
        x = label_var(x),
        y = label_var(y)
      )
  })

  output$cor_table <- shiny::renderTable({
    correlation_tests(filtered_data(), target = "ipm", vars = numeric_vars) %>%
      mutate(
        r = round(r, 3),
        p_value = fmt_p(p_value),
        conf_low = round(conf_low, 3),
        conf_high = round(conf_high, 3)
      ) %>%
      select(Indikator = label, Korelasi = r, `p-value` = p_value, `CI bawah` = conf_low, `CI atas` = conf_high, Arah = arah, Kekuatan = kekuatan, Signifikan = signifikan)
  })

  output$cor_text <- shiny::renderUI({
    top <- correlation_tests(filtered_data(), target = "ipm", vars = numeric_vars) %>% slice(1)
    shiny::HTML(paste0(
      "<b>Korelasi utama.</b> Indikator dengan hubungan paling kuat terhadap IPM pada filter saat ini adalah ",
      top$label, " dengan r = ", fmt_num(top$r, 3), " dan p-value ", fmt_p(top$p_value), ". ",
      "Baca arah korelasi bersama konteks: hubungan negatif pada kemiskinan biasanya berarti tekanan sosial ekonomi terhadap kualitas hidup; hubungan positif pada layanan dasar berarti indikator tersebut bergerak searah dengan IPM."
    ))
  })

  output$coef_plot <- shiny::renderPlot({
    d <- filtered_data()
    shiny::req(nrow(d) > 20)
    model <- fit_ipm_model(d)
    broom::tidy(model) %>%
      filter(term != "(Intercept)") %>%
      mutate(term = stringr::str_replace(term, "log_pdrb_perkapita", "log(PDRB per kapita)")) %>%
      ggplot(aes(x = reorder(term, estimate), y = estimate, fill = estimate > 0)) +
      geom_col(width = 0.72) +
      geom_hline(yintercept = 0, color = "gray30") +
      coord_flip() +
      scale_fill_manual(values = c("TRUE" = "#2166AC", "FALSE" = "#B2182B"), guide = "none") +
      labs(
        title = "Koefisien Regresi terhadap IPM",
        subtitle = "Koefisien positif berarti bergerak searah dengan IPM setelah variabel lain dikontrol.",
        x = NULL,
        y = "Koefisien"
      )
  })

  output$reg_table <- shiny::renderTable({
    d <- filtered_data()
    shiny::req(nrow(d) > 20)
    fit_ipm_model(d) %>%
      broom::tidy(conf.int = TRUE) %>%
      mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
      rename(Variabel = term, Estimasi = estimate, `Std. Error` = std.error, Statistik = statistic, `p-value` = p.value)
  })

  output$resid_plot <- shiny::renderPlot({
    d <- filtered_data()
    shiny::req(nrow(d) > 20)
    broom::augment(fit_ipm_model(d)) %>%
      ggplot(aes(x = .fitted, y = .resid)) +
      geom_point(alpha = 0.45, color = "#2563EB") +
      geom_hline(yintercept = 0, color = "#B00020", linetype = "dashed") +
      geom_smooth(se = FALSE, color = "#111827") +
      labs(
        title = "Diagnostik Regresi: Residual vs Fitted",
        subtitle = "Pola acak di sekitar nol lebih baik daripada pola melengkung atau kipas.",
        x = "IPM prediksi",
        y = "Residual"
      )
  })

  output$reg_text <- shiny::renderUI({
    d <- filtered_data()
    if (nrow(d) <= 20) {
      return(shiny::HTML("Data terfilter terlalu sedikit untuk regresi yang stabil. Perluas filter provinsi atau tahun."))
    }
    glance <- broom::glance(fit_ipm_model(d))
    shiny::HTML(paste0(
      "<b>Interpretasi model.</b> Adjusted R-squared model adalah ", fmt_num(glance$adj.r.squared, 3), ". ",
      "Artinya, model menjelaskan sebagian variasi IPM melalui kombinasi ekonomi, kemiskinan, pengangguran, pendidikan, kesehatan, internet, jalan, dan air bersih. ",
      "Koefisien tidak boleh dibaca sebagai kausalitas mutlak, tetapi sebagai hubungan bersyarat setelah variabel lain dikontrol."
    ))
  })

  output$missing_plot <- shiny::renderPlot({
    missing_report %>%
      ggplot(aes(x = reorder(variabel, jumlah_missing), y = jumlah_missing)) +
      geom_col(fill = "#8B1E3F", width = 0.72) +
      coord_flip() +
      labs(
        title = "Missing Value pada Dataset Awal",
        subtitle = "Missing value ditangani dengan median imputation pada variabel numerik.",
        x = NULL,
        y = "Jumlah missing"
      )
  })

  output$outlier_plot <- shiny::renderPlot({
    d <- filtered_data()
    outlier_cols <- paste0("outlier_", numeric_vars)
    counts <- data.frame(
      variabel = variable_labels[numeric_vars],
      jumlah_outlier = sapply(outlier_cols, function(v) sum(d[[v]], na.rm = TRUE))
    )
    ggplot(counts, aes(x = reorder(variabel, jumlah_outlier), y = jumlah_outlier)) +
      geom_col(fill = "#B2182B", width = 0.72) +
      coord_flip() +
      labs(
        title = "Jumlah Outlier IQR per Indikator",
        subtitle = "Outlier dihitung ulang dari dataset bersih hasil imputasi median.",
        x = NULL,
        y = "Jumlah outlier"
      )
  })

  output$risk_map <- leaflet::renderLeaflet({
    p <- filtered_prov()
    shiny::req(nrow(p) > 0)
    q_ipm <- quantile(p$ipm, 0.25, na.rm = TRUE)
    q_pov <- quantile(p$kemiskinan, 0.75, na.rm = TRUE)
    q_water <- quantile(p$air_bersih, 0.25, na.rm = TRUE)
    q_road <- quantile(p$jalan_baik, 0.25, na.rm = TRUE)

    p <- p %>%
      mutate(
        kategori_risiko = case_when(
          ipm <= q_ipm & kemiskinan >= q_pov ~ "IPM rendah + kemiskinan tinggi",
          ipm <= q_ipm & air_bersih <= q_water ~ "IPM rendah + air bersih rendah",
          ipm <= q_ipm & jalan_baik <= q_road ~ "IPM rendah + jalan baik rendah",
          TRUE ~ "Tidak masuk kuadran kritis"
        )
      )

    map_data <- indo_map %>% left_join(p, by = "prov_key")
    pal <- leaflet::colorFactor(
      palette = c(
        "IPM rendah + kemiskinan tinggi" = "#B2182B",
        "IPM rendah + air bersih rendah" = "#EF8A62",
        "IPM rendah + jalan baik rendah" = "#2166AC",
        "Tidak masuk kuadran kritis" = "#D1E5F0"
      ),
      domain = map_data$kategori_risiko,
      na.color = "#E5E7EB"
    )

    leaflet::leaflet(map_data) %>%
      leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) %>%
      leaflet::addPolygons(
        fillColor = ~pal(kategori_risiko),
        fillOpacity = 0.85,
        color = "white",
        weight = 0.7,
        popup = ~paste0(
          "<b>", provinsi_peta, "</b><br/>",
          "Kategori: ", kategori_risiko, "<br/>",
          "IPM: ", fmt_num(ipm, 2), "<br/>",
          "Kemiskinan: ", fmt_num(kemiskinan, 2), "%"
        )
      ) %>%
      leaflet::addLegend("bottomright", pal = pal, values = ~kategori_risiko, title = "Kategori risiko")
  })

  output$outlier_table <- shiny::renderTable({
    filtered_data() %>%
      filter(jumlah_outlier_iqr > 0) %>%
      select(wilayah, provinsi, tahun, all_of(numeric_vars), jumlah_outlier_iqr, catatan_data) %>%
      arrange(desc(jumlah_outlier_iqr)) %>%
      head(input$n_rows) %>%
      mutate(across(all_of(numeric_vars), ~ round(.x, 2)))
  })

  output$outlier_text <- shiny::renderUI({
    d <- filtered_data()
    shiny::HTML(paste0(
      "<b>Catatan kualitas data.</b> Ada ", sum(d$jumlah_outlier_iqr > 0), " observasi terfilter yang memiliki minimal satu outlier IQR. ",
      "Outlier dapat berarti wilayah sangat ekstrem atau data perlu diverifikasi. Jangan langsung dihapus tanpa alasan statistik dan konteks substantif."
    ))
  })

  output$data_table <- shiny::renderTable({
    filtered_data() %>%
      select(wilayah, provinsi, tahun, all_of(numeric_vars), catatan_data, jumlah_outlier_iqr) %>%
      head(input$n_rows) %>%
      mutate(across(all_of(numeric_vars), ~ round(.x, 2)))
  })

  output$download_filtered <- shiny::downloadHandler(
    filename = function() paste0("data_pembangunan_terfilter_", Sys.Date(), ".csv"),
    content = function(file) {
      readr::write_csv(filtered_data(), file)
    }
  )
}

shiny::shinyApp(ui, server)
