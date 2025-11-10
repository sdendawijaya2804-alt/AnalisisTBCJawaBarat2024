library(shiny)
library(bs4Dash)
library(dplyr)
library(leaflet)
library(sf)
library(DT)
library(ggplot2)
library(plotly)
library(corrplot)
library(RColorBrewer)
library(readxl)
library(stringr)
library(shinydashboard)
library(sf)
library(dplyr)
library(spdep)
library(spatialreg)
library(car)
library(DT)
library(shinycssloaders)
library(plotly)
library(viridis)
data
# ==== SETUP WORKING DIRECTORY & BACA DATA ====
setwd("C:/Users/Lenovo/Downloads/ShinyProject")
list.files("C:/Users/Lenovo/Downloads/ShinyProject")

# Baca data CSV
data <- read.csv("dataTBC.csv")
colnames(data) <- c("Kabupaten Kota", "Jumlah Penduduk", "Rumah Layak Huni", 
                    "Persentase Penduduk Miskin", "Jumlah Kasus TBC","Kepadatan Penduduk (Jiwa/KM2)")

# Proses data untuk analisis
data_processed <- data %>%
  mutate(
    Wilayah = `Kabupaten Kota`,
    Populasi = `Jumlah Penduduk`,
    Rumah_Layak_Pct = `Rumah Layak Huni`,
    Miskin_Pct = `Persentase Penduduk Miskin`,
    Kepadatan = `Kepadatan Penduduk (Jiwa/KM2)`,
    Kasus_TBC = `Jumlah Kasus TBC`,
    Wilayah_Raw = Wilayah,
    Wilayah_Clean = toupper(trimws(gsub("KABUPATEN |KOTA ", "", Wilayah))),
    Prevalensi = ifelse(!is.na(`Jumlah Kasus TBC`) & !is.na(Populasi) & Populasi > 0,
                        (`Jumlah Kasus TBC` / Populasi) * 100, NA),
    Attack_Rate = ifelse(!is.na(Kasus_TBC) & !is.na(Populasi) & Populasi > 0,
                         (Kasus_TBC / Populasi) * 100, NA),
    Incidence_Rate = Prevalensi,
    CFR = NA,
    Tipe = ifelse(grepl("^KOTA", toupper(Wilayah_Raw)), "Kota", "Kabupaten")
  )

# ==== BACA SHAPEFILE ====
batas_all <- st_read("gadm41_IDN_2.shp")

batas_jabar <- batas_all %>%
  filter(NAME_1 %in% c("West Java", "Jawa Barat", "JAWA BARAT", "WEST JAVA")) %>%
  select(NAME_2, geometry) %>%
  mutate(
    NAME_2 = toupper(NAME_2),                                # huruf besar semua
    NAME_2 = str_replace_all(NAME_2, "KABUPATEN ", ""),      # hapus "KABUPATEN "
    NAME_2 = str_replace_all(NAME_2, "KOTA ", ""),            # hapus "KOTA "
    NAME_2 = str_replace_all(NAME_2, "WADUK CIRATA", "PANGANDARAN"),  # ubah nama khusus
    NAME_2 = str_trim(NAME_2)
  )

batas_jabar <- batas_jabar %>%
  group_by(NAME_2) %>%
  summarise(geometry = sf::st_union(geometry)) %>%  # gabungkan poligon duplikat
  ungroup()

if (nrow(batas_jabar) == 0) {
  stop("ERROR: Tidak ada data Jawa Barat di shapefile!")
}

ui <- bs4DashPage(
  title = "Analisis Epidemiologi pada Kasus TBC di Jawa Barat 2024",
  
  # ===== HEADER =====
  header = bs4DashNavbar(
    skin = "light",
    status = "white",
    border = FALSE,
    sidebarIcon = icon("bars"),
    controlbarIcon = icon("gear"),
    rightUi = NULL,
    tags$head(
      tags$style(HTML("
        .main-header.navbar {
          background-color: #ed8eb8 !important;
          color: white !important;
        }
      "))
    )
  ),
  
  # ===== SIDEBAR =====
  sidebar = bs4DashSidebar(
    skin = "light",
    status = "pink",
    title = "DBD Dashboard",
    brandColor = "pink",
    opacity = 0.9,
    bs4SidebarMenu(
      bs4SidebarMenuItem("Home", tabName = "home", icon = icon("home")),
      bs4SidebarMenuItem("Data", tabName = "data", icon = icon("database")),
      bs4SidebarMenuItem("Statistika Deskriptif", tabName = "statistik", icon = icon("table")),
      bs4SidebarMenuItem("Ukuran Epidemiologi", tabName = "epidemiologi", icon = icon("calculator")),
      bs4SidebarMenuItem("Analisis & Visualisasi", tabName = "analisis", icon = icon("chart-line")),
      bs4SidebarMenuItem("Peta Distribusi", tabName = "peta", icon = icon("map")),
      bs4SidebarMenuItem("Interpretasi & Rekomendasi", tabName = "interpretasi", icon = icon("lightbulb"))
    )
  ),
  
  # ===== BODY (BENAR) =====
  body = bs4DashBody(
    
    # CSS khusus card
    tags$head(
      tags$style(HTML("
        .card-profil .card-header,
        .card-overview .card-header,
        .card-ringkas .card-header,
        .card-visual .card-header,
        .card-kontrol .card-header,
        .card-visdat .card-header,
        .card-peta .card-header {
          background-color: #932f60 !important;
          color: white !important;
          font-weight: bold;
        }
         h1, h2, h3, h4, h5, h6 {
      color: #932f60 !important;
      font-weight: bold !important;
      
        .content-header h3 {
      color: #932f60 !important;
      font-weight: bold !important;
         }
      "))
    ),
    
    bs4TabItems(
      # ---- TAB HOME ----
      bs4TabItem(
        tabName = "home",
        fluidRow(
          # CARD PROFIL PENELITI
          bs4Card(
            title = "Profil Peneliti",
            width = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            class = "card-profil",
            
            fluidRow(
              column(8,
                     tags$h4("Nama: Reira Falisha Adrevi"),
                     tags$h5("NPM: 140610230002"),
                     tags$p("Mahasiswa Statistika, Universitas Padjadjaran")
              )
            ),
            tags$hr(),
            fluidRow(
              column(8,
                     tags$h4("Nama: Shahnaz Putri Dendawijaya"),
                     tags$h5("NPM: 140610230017"),
                     tags$p("Mahasiswa Statistika, Universitas Padjadjaran")
              )
            ),
            tags$hr(),
            fluidRow(
              column(8,
                     tags$h4("Nama: Mona Yola Lumban Raja"),
                     tags$h5("NPM: 140610230081"),
                     tags$p("Mahasiswa Statistika, Universitas Padjadjaran")
              )
            )
          ),
          
          # CARD OVERVIEW DATA
          bs4Card(
            title = "Overview Dashboard",
            width = 6,
            solidHeader = TRUE,
            collapsible = TRUE,
            class = "card-overview",
            tags$p("Hal yang dapat ditemukan dalam dashboard :"),
            tags$ul(
              tags$li("Hasil perhitungan kejadian TBC dari sisi epidemiologis"),
              tags$li("Visualisasi data penelitian terhadap kasus TBC")
            ),
            tags$p("Data yang digunakan dalam analisis ini meliputi:"),
            tags$ul(
              tags$li("Jumlah kasus TBC di Jawa Barat tahun 2024"),
              tags$li("Jumlah penduduk"),
              tags$li("Persentase Penduduk Miskin"),
              tags$li("Kepadatan Penduduk"),
              tags$li("Jumlah rumah layak Huni")
            )
          )
        )
      ),
      
      # ---- TAB DATA ----
      bs4TabItem(
        tabName = "data",
        
        # Judul Halaman
        h3("Data Kasus TBC dan Faktor Pendukung di Provinsi Jawa Barat Tahun 2024"),
        br(),
        bs4Card(
          width = 12,
          solidHeader = TRUE,
          DT::dataTableOutput("tabel_data")
        )
      ),
        
      
      # ==================== TAB STATISTIK (DARI SYNTAX 2) ====================
      bs4TabItem(
        tabName = "statistik",
        h2("Statistika Deskriptif"),
        
        bs4Card(
          title = "Ringkasan Statistik Variabel Dasar",
          width = 12,
          solidHeader = TRUE,
          collapsible = TRUE,
          class = "card-ringkas",
          DTOutput("summary_stats")
        ),
        
        bs4Card(
          width = 12,
          solidHeader = TRUE,
          class = "card-visual",
          title = "Visualisasi Variabel",
          fluidRow(
            column(6,
                   selectInput("desc_variable", "Pilih Variabel:",
                               choices = c("Pilih..." = "",
                                           "Jumlah Kasus TBC" = "Kasus_TBC",
                                           "Populasi" = "Populasi",
                                           "Persentase Kemiskinan" = "Miskin_Pct",
                                           "Kepadatan Penduduk" = "Kepadatan",
                                           "Rumah Layak Huni" = "Rumah_Layak_Pct"))
            ),
            column(6,
                   selectInput("desc_plot_type", "Pilih Jenis Plot:",
                               choices = c("Histogram" = "histogram",
                                           "Boxplot" = "boxplot"))
            )
          ),
          conditionalPanel(
            condition = "input.desc_variable != ''",
            plotlyOutput("desc_plot", height = "450px")
          ),
          conditionalPanel(
            condition = "input.desc_variable == ''",
            h4(style = "text-align: center; color: #888; padding: 60px;",
               icon("chart-bar"), br(), br(),
               "Pilih variabel untuk melihat visualisasi")
          )
        )
      ),
      
      # ==================== TAB EPIDEMIOLOGI (DARI SYNTAX 2) ====================
      bs4TabItem(
        tabName = "epidemiologi",
        h2("Ukuran Epidemiologi TBC Jawa Barat 2024"),
        
        bs4Card(
          width = 12,
          solidHeader = TRUE,
          title = "Ringkasan Statistik Epidemiologi",
          DTOutput("epi_summary")
        ),
        
        bs4Card(
          width = 12,
          solidHeader = TRUE,
          title = "Detail Lengkap per Wilayah (27 Kabupaten/Kota)",
          DTOutput("epi_detail")
        )
      ),
      
      # ==================== TAB ANALISIS (DARI SYNTAX 2) ====================
      bs4TabItem(
        tabName = "analisis",
        h2("Analisis & Visualisasi"),
        
        bs4Card(
          width = 12,
          status = "info",
          solidHeader = TRUE,
          title = "Kontrol Visualisasi",
          class = "card-kontrol",
          fluidRow(
            column(4,
                   selectInput("plot_type", "Pilih Jenis Grafik:",
                               choices = c("Pilih..." = "",
                                           "Bar Chart Prevalensi" = "bar_prev",
                                           "Scatter: Layak Huni vs Prevalensi" = "scatter_layakhuni",
                                           "Scatter: Kepadatan vs Prevalensi" = "scatter_kepadatan",
                                           "Scatter: Kemiskinan vs Prevalensi" = "scatter_kemiskinan",
                                           "Distribusi Jumlah Kasus" = "dist_kasus",
                                           "Distribusi Kemiskinan" = "dist_kemiskinan",
                                           "Distribusi Kepadatan" = "dist_kepadatan",
                                           "Distribusi Rumah Layak" = "dist_rumah",
                                           "Perbandingan Kota vs Kabupaten" = "compare_type"))
            ),
            column(4,
                   selectInput("sort_order", "Urutkan:",
                               choices = c("Tertinggi ke Terendah" = "desc",
                                           "Terendah ke Tertinggi" = "asc"))
            ),
            column(4,
                   sliderInput("top_n", "Tampilkan N Wilayah Teratas:",
                               min = 5, max = 27, value = 27, step = 1)
            )
          )
        ),
        
        bs4Card(
          width = 12,
          status = "success",
          solidHeader = TRUE,
          title = "Visualisasi Data",
          class ="card.visdat",
          conditionalPanel(
            condition = "input.plot_type != ''",
            plotlyOutput("dynamic_plot", height = "500px")
          ),
          conditionalPanel(
            condition = "input.plot_type == ''",
            h4(style = "text-align: center; color: #888; padding: 80px;",
               icon("mouse-pointer"), br(), br(),
               "Pilih jenis grafik untuk melihat visualisasi")
          )
        ),
        
        bs4Card(
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          title = "Top 10 Wilayah Prevalensi Tertinggi",
          plotlyOutput("plot_top10", height = "500px")
        ),
        
        bs4Card(
          width = 12,
          status = "warning",
          solidHeader = TRUE,
          title = "Matriks Korelasi Antar Variabel",
          plotOutput("corr_plot", height = "500px")
        )
      ),
      
      # ==================== TAB PETA (DARI SYNTAX 2) ====================
      bs4TabItem(
        tabName = "peta",
        h2("Peta Distribusi TBC Jawa Barat"),
        
        bs4Card(
          width = 12,
          status = "info",
          solidHeader = TRUE,
          title = "Kontrol Peta",
          class = "card-peta",
          fluidRow(
            column(6,
                   selectInput("map_variable", "Pilih Variabel yang Ditampilkan:",
                               choices = c("Pilih..." = "",
                                           "Prevalensi TBC" = "Prevalensi",
                                           "Jumlah Kasus" = "Kasus_TBC",
                                           "Persentase Kemiskinan" = "Miskin_Pct",
                                           "Kepadatan Penduduk" = "Kepadatan"))
            ),
            column(6,
                   selectInput("map_color", "Pilih Skema Warna:",
                               choices = c("Biru" = "Blues",
                                           "Merah" = "Reds",
                                           "Hijau" = "Greens",
                                           "Ungu" = "Purples"))
            )
          )
        ),
        
        bs4Card(
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          conditionalPanel(
            condition = "input.map_variable != ''",
            leafletOutput("map_tbc", height = 600)
          ),
          conditionalPanel(
            condition = "input.map_variable == ''",
            h4(style = "text-align: center; color: #888; padding: 100px;",
               icon("map-marked-alt"), br(), br(),
               "Pilih variabel yang ingin ditampilkan di peta")
          )
        )
      ),
      
      # ==================== TAB INTERPRETASI (DARI SYNTAX 2) ====================
      bs4TabItem(
        tabName = "interpretasi",
        h2("Interpretasi & Rekomendasi"),
        uiOutput("kesimpulan")
      )
    )
  ),
  
  # ===== CONTROLBAR =====
  controlbar = bs4DashControlbar(
    pinned = TRUE,
    collapsed = TRUE,
    skin = "light",
    tags$h5("Info Tambahan"),
    tags$p("Dashboard ini dibuat guna menyelesaikan Ujian Tengah Semester Epidemiologi")
  ),
  
  # ===== FOOTER =====
  footer = bs4DashFooter(
    fixed = TRUE,
    left = "© 2025 Kelompok 5",
    right = "TBC Analysis Dashboard"
  )
)

server <- function(input, output, session) {
  
  # ==== SUMMARY STATISTICS ====
  output$summary_stats <- DT::renderDataTable({
    data_used <- if (exists("data_processed")) data_processed else data
    
    summary_data <- data.frame(
      Variabel = c("Jumlah Kasus TBC", "Populasi",
                   "Kemiskinan (%)", "Kepadatan (jiwa/km²)", "Rumah Layak (%)"),
      Mean = c(mean(data_used$`Jumlah Kasus TBC`, na.rm = TRUE),
               mean(data_used$`Jumlah Penduduk`, na.rm = TRUE),
               mean(data_used$`Persentase Penduduk Miskin`, na.rm = TRUE),
               mean(data_used$`Kepadatan Penduduk (Jiwa/KM2)`, na.rm = TRUE),
               mean(data_used$`Rumah Layak Huni`, na.rm = TRUE)),
      Median = c(median(data_used$`Jumlah Kasus TBC`, na.rm = TRUE),
                 median(data_used$`Jumlah Penduduk`, na.rm = TRUE),
                 median(data_used$`Persentase Penduduk Miskin`, na.rm = TRUE),
                 median(data_used$`Kepadatan Penduduk (Jiwa/KM2)`, na.rm = TRUE),
                 median(data_used$`Rumah Layak Huni`, na.rm = TRUE)),
      SD = c(sd(data_used$`Jumlah Kasus TBC`, na.rm = TRUE),
             sd(data_used$`Jumlah Penduduk`, na.rm = TRUE),
             sd(data_used$`Persentase Penduduk Miskin`, na.rm = TRUE),
             sd(data_used$`Kepadatan Penduduk (Jiwa/KM2)`, na.rm = TRUE),
             sd(data_used$`Rumah Layak Huni`, na.rm = TRUE)),
      Min = c(min(data_used$`Jumlah Kasus TBC`, na.rm = TRUE),
              min(data_used$`Jumlah Penduduk`, na.rm = TRUE),
              min(data_used$`Persentase Penduduk Miskin`, na.rm = TRUE),
              min(data_used$`Kepadatan Penduduk (Jiwa/KM2)`, na.rm = TRUE),
              min(data_used$`Rumah Layak Huni`, na.rm = TRUE)),
      Max = c(max(data_used$`Jumlah Kasus TBC`, na.rm = TRUE),
              max(data_used$`Jumlah Penduduk`, na.rm = TRUE),
              max(data_used$`Persentase Penduduk Miskin`, na.rm = TRUE),
              max(data_used$`Kepadatan Penduduk (Jiwa/KM2)`, na.rm = TRUE),
              max(data_used$`Rumah Layak Huni`, na.rm = TRUE))
    )
    
    DT::datatable(summary_data,
                  options = list(dom = 't', pageLength = 10),
                  rownames = FALSE) %>%
      DT::formatRound(c("Mean", "Median", "SD", "Min", "Max"), 2)
  })
  
    # ==== TABEL DATA ====
  data <- read.csv("dataTBC.csv", header = TRUE)
  #Output tabel
  output$tabel_data <- DT::renderDataTable({
    DT::datatable(
      data,
      options = list(
        pageLength = 10,
        autoWidth = TRUE,
        scrollX = TRUE
      )
    )
  })
 
  # ==================== PLOT STATISTIKA DESKRIPTIF ====================
  output$desc_plot <- renderPlotly({
    req(input$desc_variable, input$desc_plot_type)
    
    df <- data_processed %>% filter(!is.na(.data[[input$desc_variable]]))
    validate(need(nrow(df) > 0, "Data tidak tersedia untuk variabel ini."))
    
    var_labels <- c(
      "Kasus_TBC" = "Jumlah Kasus TBC",
      "Populasi" = "Populasi",
      "Miskin_Pct" = "Persentase Kemiskinan (%)",
      "Kepadatan" = "Kepadatan Penduduk (jiwa/km²)",
      "Rumah_Layak_Pct" = "Rumah Layak Huni (%)"
    )
    
    var_colors <- c(
      "Kasus_TBC" = "#E74C3C",
      "Populasi" = "#3498DB",
      "Miskin_Pct" = "#F39C12",
      "Kepadatan" = "#9B59B6",
      "Rumah_Layak_Pct" = "#27AE60"
    )
    
    var_name <- var_labels[[input$desc_variable]]
    var_color <- var_colors[[input$desc_variable]]
    
    if (input$desc_plot_type == "histogram") {
      p <- ggplot(df, aes(x = .data[[input$desc_variable]])) +
        geom_histogram(aes(y = ..density..), bins = 15,
                       fill = var_color, alpha = 0.7, color = "white") +
        geom_density(color = "#932f60", size = 1.2) +
        labs(
          x = var_name, y = "Kerapatan (Density)",
          title = paste("Distribusi", var_name)
        ) +
        theme_minimal(base_size = 13)
    } else {
      p <- ggplot(df, aes(y = .data[[input$desc_variable]], x = "")) +
        geom_boxplot(fill = var_color, alpha = 0.7, color = "#932f60", width = 0.4) +
        geom_jitter(width = 0.1, alpha = 0.4, size = 2, color = "#932f60") +
        labs(
          y = var_name, x = "",
          title = paste("Boxplot", var_name)
        ) +
        theme_minimal(base_size = 13) +
        theme(axis.text.x = element_blank())
    }
    
    ggplotly(p) %>%
      layout(hoverlabel = list(bgcolor = "white"))
  })

  
  # ==================== EPIDEMIOLOGI RINGKASAN ====================
  output$epi_summary <- renderDT({
    summary_data <- data.frame(
      Indikator = c(
        "Total Populasi Jawa Barat",
        "Total Kasus TBC",
        "Crude Prevalence Rate (per 100.000)",
        "Attack Rate Rata-rata (%)",
        "Wilayah Prevalensi Tertinggi",
        "Nilai Prevalensi Tertinggi (per 100.000)",
        "Wilayah Prevalensi Terendah",
        "Nilai Prevalensi Terendah (per 100.000)",
        "Standar Deviasi Prevalensi",
        "Koefisien Variasi (%)"
      ),
      Nilai = c(
        format(sum(data_processed$Populasi, na.rm = TRUE), big.mark = "."),
        format(sum(data_processed$Kasus_TBC, na.rm = TRUE), big.mark = "."),
        round((sum(data_processed$Kasus_TBC, na.rm = TRUE) / sum(data_processed$Populasi, na.rm = TRUE)) * 100000, 2),
        round(mean(data_processed$Attack_Rate, na.rm = TRUE), 2),
        data_processed$Wilayah_Clean[which.max(data_processed$Prevalensi)],
        round(max(data_processed$Prevalensi, na.rm = TRUE), 2),
        data_processed$Wilayah_Clean[which.min(data_processed$Prevalensi)],
        round(min(data_processed$Prevalensi, na.rm = TRUE), 2),
        round(sd(data_processed$Prevalensi, na.rm = TRUE), 2),
        round((sd(data_processed$Prevalensi, na.rm = TRUE) / mean(data_processed$Prevalensi, na.rm = TRUE)) * 100, 2)
      ),
      stringsAsFactors = FALSE
    )
    
    datatable(
      summary_data,
      options = list(
        dom = 't',
        pageLength = 15,
        columnDefs = list(list(width = '60%', targets = 0))
      ),
      rownames = FALSE
    ) %>%
      formatStyle(
        'Indikator',
        fontWeight = 'bold',
        color = '#932f60'
      ) %>%
      formatStyle(
        'Nilai',
        backgroundColor = '#F8F9FA'
      )
  })
  
  # ==================== EPIDEMIOLOGI DETAIL ====================
  output$epi_detail <- renderDT({
    df <- data_processed %>% arrange(desc(Prevalensi))
    
    detail_table <- df %>%
      select(Wilayah_Raw, Tipe, Populasi, Kasus_TBC, Prevalensi, Attack_Rate,
             Rumah_Layak_Pct, Miskin_Pct, Kepadatan) %>%
      mutate(
        Populasi = format(Populasi, big.mark = "."),
        Kasus_TBC = format(Kasus_TBC, big.mark = "."),
        Prevalensi = round(Prevalensi, 2),
        Attack_Rate = round(Attack_Rate, 3),
        Rumah_Layak_Pct = round(Rumah_Layak_Pct, 2),
        Miskin_Pct = round(Miskin_Pct, 2),
        Kepadatan = round(Kepadatan, 2)
      )
    
    colnames(detail_table) <- c(
      "Wilayah", "Tipe", "Populasi", "Kasus TBC",
      "Prevalensi (/100k)", "Attack Rate (%)",
      "Rumah Layak (%)", "Kemiskinan (%)", "Kepadatan (jiwa/km²)"
    )
    
    datatable(
      detail_table,
      options = list(
        pageLength = 27,
        scrollX = TRUE,
        scrollY = "450px",
        language = list(url = '//cdn.datatables.net/plug-ins/1.10.11/i18n/Indonesian.json')
      ),
      rownames = FALSE
    ) %>%
      formatStyle(
        'Prevalensi (/100k)',
        backgroundColor = styleInterval(c(300, 500, 700),
                                        c('#E8F5E9', '#FFF9C4', '#FFCCBC', '#EF9A9A'))
      ) %>%
      formatStyle(
        'Attack Rate (%)',
        backgroundColor = styleInterval(c(0.3, 0.5, 0.7),
                                        c('#E8F5E9', '#FFF9C4', '#FFCCBC', '#EF9A9A'))
      )
  })

  
  
# ==================== PLOT DISTRIBUSI PER VARIABEL ====================
    # ======== Filter & urutkan data sesuai input ========
    filtered_data <- reactive({
      dat <- data_processed
      
      # Urutkan
      if (input$sort_order == "desc") {
        dat <- dat %>% arrange(desc(Prevalensi))
      } else {
        dat <- dat %>% arrange(Prevalensi)
      }
      
      # Ambil N wilayah teratas
      head(dat, input$top_n)
    })
    
    # ======== Output untuk plot utama ========
    output$dynamic_plot <- renderPlotly({
      req(input$plot_type)
      df <- filtered_data()
      p <- NULL  # inisialisasi plot kosong
      
      # --- Jenis Grafik: Bar Chart Prevalensi ---
      if (input$plot_type == "bar_prev") {
        df_plot <- df %>%
          arrange(
            if (input$sort_order == "desc") desc(Prevalensi) else Prevalensi
          ) %>%
          head(input$top_n)
        
        p <- ggplot(df, aes(x = factor(`Kabupaten Kota`, levels = df$`Kabupaten Kota`),
                            y = Prevalensi, fill = `Kabupaten Kota`)) +
          geom_bar(stat = "identity", show.legend = FALSE) +
          coord_flip() +
          labs(x = "Wilayah", y = "Prevalensi (%)",
               title = paste("Prevalensi TBC di", input$top_n, "Wilayah Teratas")) +
          theme_minimal(base_size = 14)
      }
      
      # --- Scatter Plot: Layak Huni vs Prevalensi ---
      else if (input$plot_type == "scatter_layakhuni") {
        p <- ggplot(df, aes(x = `Rumah Layak Huni`, y = Prevalensi, text = `Kabupaten Kota`)) +
          geom_point(size = 4, color = "#0072B2") +
          labs(x = "Persentase Layak Huni", y = "Prevalensi (%)",
               title = "Hubungan Rumah Layak Huni dan Prevalensi TBC") +
          theme_minimal(base_size = 14)
      }
      
      # --- Scatter Plot: Kepadatan vs Prevalensi ---
      else if (input$plot_type == "scatter_kepadatan") {
        p <- ggplot(df, aes(x = `Kepadatan Penduduk (Jiwa/KM2)`, y = Prevalensi, text = Wilayah)) +
          geom_point(size = 4, color = "#E69F00") +
          labs(x = "Kepadatan Penduduk", y = "Prevalensi (%)",
               title = "Hubungan Kepadatan dan Prevalensi TBC") +
          theme_minimal(base_size = 14)
      }
      
      # --- Scatter Plot: Kemiskinan vs Prevalensi ---
      else if (input$plot_type == "scatter_kemiskinan") {
        p <- ggplot(df, aes(x = `Persentase Penduduk Miskin`, y = Prevalensi, text = Wilayah)) +
          geom_point(size = 4, color = "#D55E00") +
          labs(x = "Persentase Penduduk Miskin", y = "Prevalensi (%)",
               title = "Hubungan Kemiskinan dan Prevalensi TBC") +
          theme_minimal(base_size = 14)
      }
      
      # --- Distribusi Jumlah Kasus ---
      else if (input$plot_type == "dist_kasus") {
        p <- ggplot(df, aes(x = Kasus_TBC)) +
          geom_histogram(fill = "#56B4E9", color = "white", bins = 10) +
          labs(x = "Jumlah Kasus", y = "Frekuensi", title = "Distribusi Jumlah Kasus TBC") +
          theme_minimal(base_size = 14)
      }
      
      # --- Distribusi Kemiskinan ---
      else if (input$plot_type == "dist_kemiskinan") {
        p <- ggplot(df, aes(x = `Persentase Penduduk Miskin`)) +
          geom_histogram(fill = "#E69F00", color = "white", bins = 10) +
          labs(x = "Persentase Penduduk Miskin", y = "Frekuensi",
               title = "Distribusi Persentase Kemiskinan") +
          theme_minimal(base_size = 14)
      }
      
      # --- Distribusi Kepadatan ---
      else if (input$plot_type == "dist_kepadatan") {
        p <- ggplot(df, aes(x = `Kepadatan Penduduk (Jiwa/KM2)`)) +
          geom_histogram(fill = "#009E73", color = "white", bins = 10) +
          labs(x = "Kepadatan Penduduk", y = "Frekuensi",
               title = "Distribusi Kepadatan Penduduk") +
          theme_minimal(base_size = 14)
      }
      
      # --- Distribusi Rumah Layak Huni
      else if (input$plot_type == "dist_rumah") {
        p <- ggplot(df, aes(x = `Rumah Layak Huni`)) +
          geom_histogram(fill = "#D55E00", color = "white", bins = 10) +
          labs(x = "Persentase Rumah Layak Huni", y = "Frekuensi",
               title = "Distribusi Rumah Layak Huni") +
          theme_minimal(base_size = 14)
      }
      
      
      # --- Perbandingan Kota vs Kabupaten ---
      else if (input$plot_type == "compare_type") {
        p <- ggplot(df, aes(x = Tipe, y = Prevalensi, fill = Tipe)) +
          geom_boxplot(show.legend = FALSE) +
          labs(x = "Tipe Wilayah", y = "Prevalensi (%)", title = "Perbandingan Kota dan Kabupaten") +
          theme_minimal(base_size = 14)
      }
      
      # Convert ke Plotly
      ggplotly(p, tooltip = "text")
    })
    
    # ======== Plot tambahan: Top 10 Wilayah ========
    output$plot_top10 <- renderPlotly({
      top10 <- data_processed %>% arrange(desc(Prevalensi)) %>% head(10)
      
      p <- ggplot(top10, aes(x = reorder(Wilayah, Prevalensi), y = Prevalensi, fill = Wilayah)) +
        geom_bar(stat = "identity", show.legend = FALSE) +
        coord_flip() +
        labs(x = "Wilayah", y = "Prevalensi (%)", title = "Top 10 Wilayah dengan Prevalensi Tertinggi") +
        theme_minimal(base_size = 14)
      
      ggplotly(p)
    })
    
    # ======== Plot tambahan: Matriks Korelasi ========
    output$corr_plot <- renderPlot({
      num_cols <- data_processed  %>% select(Prevalensi, Sanitasi, Kepadatan, Kemiskinan, Kasus, RumahLayak)
      corr <- round(cor(num_cols), 2)
      melted <- melt(corr)
      
      ggplot(melted, aes(x = Var1, y = Var2, fill = value)) +
        geom_tile() +
        geom_text(aes(label = value), color = "white", size = 5) +
        scale_fill_gradient2(low = "#56B4E9", high = "#D55E00", mid = "white", midpoint = 0) +
        labs(title = "Matriks Korelasi Antar Variabel", x = "", y = "") +
        theme_minimal(base_size = 14)
    })


# ==================== KORELASI ====================
output$corr_plot <- renderPlot({
  req(filtered_data())
  cor_data <- filtered_data() %>% 
    select(Prevalensi, Rumah_Layak_Pct, Miskin_Pct, Kepadatan) %>%
    na.omit()
  
  if (nrow(cor_data) > 2) {
    cor_matrix <- cor(cor_data)
    
    colnames(cor_matrix) <- c("Prevalensi\nTBC", "Rumah\nLayak (%)", 
                              "Kemiskinan\n(%)", "Kepadatan\nPenduduk")
    rownames(cor_matrix) <- colnames(cor_matrix)
    
    corrplot(
      cor_matrix, 
      method = "color", 
      type = "upper", 
      addCoef.col = "black",
      number.cex = 1.2,
      tl.col = "black", 
      tl.srt = 45,
      tl.cex = 1.1,
      col = colorRampPalette(c("#0D1B2A", "white", "#5DADE2"))(200),
      title = "Matriks Korelasi Antar Variabel", 
      mar = c(0, 0, 2, 0),
      cl.cex = 1,
      addgrid.col = "gray90"
    )
  } else {
    plot.new()
    text(0.5, 0.5, "Data tidak cukup untuk membuat korelasi", cex = 1.5, col = "red")
  }
})

  # --- Peta Distribusi TBC ---
  output$map_tbc <- renderLeaflet({
    req(input$map_variable)
    
    merged <- batas_jabar %>%
      left_join(data_processed, by = c("NAME_2" = "Wilayah_Clean"))
    
    # Ambil kolom yang dipilih user
    val <- merged[[input$map_variable]]
    
    # Konversi ke numeric tanpa hapus titik desimal
    val <- suppressWarnings(as.numeric(val))
    merged$val <- val
    
    # Cek apakah berhasil konversi
    if (all(is.na(val))) {
      showNotification("Variabel tidak bisa dikonversi menjadi numerik.", type = "error")
      return(leaflet() %>% addTiles())
    }
    
    # Buat palette
    pal <- colorNumeric(
      palette = input$map_color,
      domain = val,
      na.color = "transparent"
    )
    
    leaflet(merged) %>%
      addProviderTiles("CartoDB.Positron") %>%
      addPolygons(
        fillColor = ~pal(val),
        color = "white",
        weight = 1,
        opacity = 1,
        fillOpacity = 0.7,
        label = lapply(
          paste0(
            "<b>", merged$NAME_2, "</b><br>",
            input$map_variable, ": ", formatC(merged$val, format = "f", digits = 2, big.mark = ",")
          ),
          HTML
        ),
        labelOptions = labelOptions(
          style = list(
            "font-weight" = "normal",
            padding = "6px 10px",
            "background-color" = "rgba(255,255,255,0.8)",
            "border-radius" = "6px"
          ),
          textsize = "13px",
          direction = "auto",
          opacity = 0.9
        )
      ) %>%
      addLegend(
        pal = pal,
        values = val,
        title = input$map_variable,
        opacity = 0.7
      )
  })
  
  
  # ==================== INTERPRETASI ====================
  output$kesimpulan <- renderUI({
    # pakai data langsung, bukan reactive()
    df <- data_processed
    
    # pastikan kolom utama ada
    req(df$Prevalensi, df$Wilayah_Clean)
    
    # --- Wilayah dengan nilai ekstrem ---
    wilayah_max <- df$Wilayah_Clean[which.max(df$Prevalensi)]
    prev_max <- round(max(df$Prevalensi, na.rm = TRUE), 2)
    wilayah_min <- df$Wilayah_Clean[which.min(df$Prevalensi)]
    prev_min <- round(min(df$Prevalensi, na.rm = TRUE), 2)
    
    # --- Korelasi antar variabel ---
    cor_sanitasi <- if ("Rumah_Layak_Pct" %in% names(df)) round(cor(df$Prevalensi, df$Rumah_Layak_Pct, use = "complete.obs"), 3) else NA
    cor_kemiskinan <- if ("Miskin_Pct" %in% names(df)) round(cor(df$Prevalensi, df$Miskin_Pct, use = "complete.obs"), 3) else NA
    cor_kepadatan <- if ("Kepadatan" %in% names(df)) round(cor(df$Prevalensi, df$Kepadatan, use = "complete.obs"), 3) else NA
    
    # --- Fungsi interpretasi korelasi ---
    interpret_cor <- function(r) {
      if (is.na(r)) return("-")
      abs_r <- abs(r)
      strength <- ifelse(abs_r >= 0.7, "Kuat",
                         ifelse(abs_r >= 0.4, "Sedang", "Lemah"))
      direction <- ifelse(r > 0, "Positif", "Negatif")
      paste(direction, "-", strength)
    }
    
    # --- Rata-rata per tipe wilayah ---
    avg_kota <- if ("Tipe" %in% names(df)) df %>% filter(Tipe == "Kota") %>% summarise(avg = mean(Prevalensi, na.rm = TRUE)) %>% pull(avg) else NA
    avg_kab <- if ("Tipe" %in% names(df)) df %>% filter(Tipe == "Kabupaten") %>% summarise(avg = mean(Prevalensi, na.rm = TRUE)) %>% pull(avg) else NA
    
    # --- Box kesimpulan ---
    box(width = 12, status = "info", solidHeader = TRUE,
        title = "Kesimpulan & Rekomendasi",
        HTML(paste0(
          "<div style='padding: 15px;'>",
          "<h3 style='color: #0D1B2A; border-bottom: 2px solid #0D1B2A; padding-bottom: 10px;'>Temuan Utama</h3>",
          
          "<div style='background: #E8F4F8; padding: 15px; border-radius: 5px; margin: 15px 0;'>",
          "<h4 style='color: #0D1B2A;'>Gambaran Umum</h4>",
          "<ul style='line-height: 1.8;'>",
          "<li><strong>Total Populasi:</strong> ", format(sum(df$Populasi, na.rm = TRUE), big.mark = "."), " jiwa</li>",
          "<li><strong>Total Kasus TBC:</strong> ", format(sum(df$Kasus_TBC, na.rm = TRUE), big.mark = "."), " kasus</li>",
          "<li><strong>Crude Prevalence Rate:</strong> ",
          round((sum(df$Kasus_TBC, na.rm = TRUE) / sum(df$Populasi, na.rm = TRUE)) * 100000, 2),
          " per 100.000 penduduk</li>",
          "<li><strong>Prevalensi Rata-rata:</strong> ", round(mean(df$Prevalensi, na.rm = TRUE), 2), " per 100.000 penduduk</li>",
          "</ul>",
          "</div>",
          
          "<div style='background: #FFE8E8; padding: 15px; border-radius: 5px; margin: 15px 0;'>",
          "<h4 style='color: #C62828;'>Wilayah Prioritas</h4>",
          "<ul style='line-height: 1.8;'>",
          "<li><strong>Prevalensi Tertinggi:</strong> <span style='color: #C62828; font-weight: bold;'>",
          wilayah_max, "</span> (", prev_max, " %)</li>",
          "<li><strong>Prevalensi Terendah:</strong> <span style='color: #2E7D32; font-weight: bold;'>",
          wilayah_min, "</span> (", prev_min, " %)</li>",
          "</ul>",
          "</div>",
          
          "<div style='background: #F3E5F5; padding: 15px; border-radius: 5px; margin: 15px 0;'>",
          "<h4 style='color: #0D1B2A;'>Perbandingan Tipe Wilayah</h4>",
          "<ul style='line-height: 1.8;'>",
          "<li><strong>Prevalensi Rata-rata Kota:</strong> ", round(avg_kota, 2), "</li>",
          "<li><strong>Prevalensi Rata-rata Kabupaten:</strong> ", round(avg_kab, 2), "</li>",
          "</ul>",
          "</div>",
          
          "<div style='background: #FFF9E6; padding: 15px; border-radius: 5px; margin: 15px 0;'>",
          "<h4 style='color: #0D1B2A;'>Analisis Faktor Risiko</h4>",
          "<table style='width:100%; border-collapse: collapse;'>",
          "<tr style='background:#FFF; border-bottom:2px solid #0D1B2A;'>",
          "<th style='padding:10px;'>Variabel</th>",
          "<th style='padding:10px;'>Korelasi</th>",
          "<th style='padding:10px;'>Interpretasi</th></tr>",
          
          if (!is.na(cor_sanitasi))
            paste0("<tr><td>Rumah Layak Huni</td><td>", cor_sanitasi, "</td><td>", interpret_cor(cor_sanitasi), "</td></tr>"),
          if (!is.na(cor_kemiskinan))
            paste0("<tr><td>Kemiskinan</td><td>", cor_kemiskinan, "</td><td>", interpret_cor(cor_kemiskinan), "</td></tr>"),
          if (!is.na(cor_kepadatan))
            paste0("<tr><td>Kepadatan Penduduk</td><td>", cor_kepadatan, "</td><td>", interpret_cor(cor_kepadatan), "</td></tr>"),
          "</table>",
          "</div>",
          "</div>"
        ))
    )
  })
  
}
  
  
  


shinyApp(ui = ui, server = server)
