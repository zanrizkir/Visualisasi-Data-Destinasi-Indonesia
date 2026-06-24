# Import library
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(purrr)
library(tidyr)
library(scales)
library(leaflet)
library(readxl)

# Load dan gabung data
file <- "D:/kuliah/SMI/M12/Data Wilayah-Destinasi-Pengunjung.xlsx"

tabel_wilayah <- read_excel(file, sheet = "Tabel Wilayah")
tabel_destinasi <- read_excel(file, sheet = "Tabel Destinasi")
tabel_pengunjung <- read_excel(file, sheet = "Tabel Pengunjung")

Destinasi <- tabel_pengunjung %>%
  left_join(tabel_destinasi, by = c("Kode_Destinasi" = "Kode_Destinasi")) %>%
  left_join(tabel_wilayah, by = c("Kode_Wilayah" = "Kode_wilayah")) %>%
  mutate(Total_Pengunjung = Pengunjung_Mancanegara + Pengunjung_Nusantara,
         Total_Pendapatan = Total_Pengunjung * Harga_Tiket) %>%
  select(Kode_Destinasi, Nama_Destinasi, Jenis_Destinasi, Deskripsi, 
         Nama_Kota, Provinsi, Longitude, Latitude, Tahun, 
         Pengunjung_Mancanegara, Pengunjung_Nusantara, Total_Pengunjung, 
         Harga_Tiket, Total_Pendapatan)

# Menyiapkan pilihan dropdown
jenis_wisata <- Destinasi %>%
  split(.$Jenis_Destinasi) %>%
  map(~unique(.$Jenis_Destinasi))
jenis_wisata$Semua_Jenis <- "All Jenis"

year_list <- Destinasi %>%
  split(.$Tahun) %>%
  map(~unique(.$Tahun))
year_list$Semua_Tahun <- "All Years"

# Fungsi format angka
formatPendapatan <- function(amount) {
  if (amount >= 1e12) {
    return(paste("Rp", scales::number(amount/1e12, accuracy = 0.01), "T"))
  } else if (amount >= 1e9) {
    return(paste0("Rp", scales::number(amount/1e9, accuracy = 0.01), "M"))
  } else if (amount >= 1e6) {
    return(paste0("Rp", scales::number(amount/1e6, accuracy = 0.01), "Juta"))
  } else {
    return(paste0("Rp", scales::number(amount, accuracy = 1)))
  }
}

# Membuat UI
ui <- shinyUI(
  dashboardPage(title = "M12 Visualisasi Data",
                dashboardHeader(title = "Destinasi Indonesia", titleWidth = 250),
                dashboardSidebar(
                  sidebarMenu(
                    selectInput(inputId = "jenisdestinasi", label = "Pilih Jenis Destinasi", choices = jenis_wisata, selected = "All Jenis", selectize = FALSE),
                    selectInput(inputId = "year", label = "Pilih Tahun", choices = year_list, selected = "All Years", selectize = FALSE)
                  )
                ),
                dashboardBody(
                  fluidRow(
                    valueBoxOutput("total_mancanegara", width = 3),
                    valueBoxOutput("total_nusantara", width = 3),
                    valueBoxOutput("total_pengunjung", width = 3),
                    valueBoxOutput("totalpendapatan", width = 3)
                  ),
                  fluidRow(
                    box(title = "Top 10 Destinasi Paling Banyak Dikunjungi", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = 6, plotOutput("top_destinations")),
                    box(title = "Jumlah Pengunjung Berdasarkan Provinsi", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = 6, plotOutput("donut_chart"))
                  ),
                  fluidRow(
                    box(title = "Peta Kota Destinasi", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = 12, leafletOutput("destination_map", height = 500))
                  )
                )
  )
)

# Membuat Server
server <- function(input, output, session) {
  showNotification("SMI M12 Visualisasi Data", duration = NULL, type = "message")
  
  # Filter data reaktif
  filtered_data <- reactive({
    res <- Destinasi
    if (input$jenisdestinasi != "All Jenis") {
      res <- filter(res, Jenis_Destinasi == input$jenisdestinasi)
    }
    if (input$year != "All Years") {
      res <- filter(res, Tahun == as.numeric(input$year))
    }
    res
  })
  
  # Output Value Box
  output$total_mancanegara <- renderValueBox({
    total <- sum(filtered_data()$Pengunjung_Mancanegara, na.rm = TRUE)
    valueBox(value = formatC(total, format = "d", big.mark = ","), subtitle = "Pengujung Mancanegara", icon = icon("plane"), color = "blue")
  })
  
  output$total_nusantara <- renderValueBox({
    total <- sum(filtered_data()$Pengunjung_Nusantara, na.rm = TRUE)
    valueBox(value = formatC(total, format = "d", big.mark = ","), subtitle = "Pengujung Lokal", icon = icon("home"), color = "green")
  })
  
  output$total_pengunjung <- renderValueBox({
    total <- sum(filtered_data()$Total_Pengunjung, na.rm = TRUE)
    valueBox(value = formatC(total, format = "d", big.mark = ","), subtitle = "Total Pengujung", icon = icon("users"), color = "red")
  })
  
  output$totalpendapatan <- renderValueBox({
    total <- sum(filtered_data()$Total_Pendapatan, na.rm = TRUE)
    valueBox(value = formatPendapatan(total), subtitle = "Total Pendapatan", icon = icon("money-bill-wave"), color = "purple")
  })
  
  # Output Bar Chart
  output$top_destinations <- renderPlot({
    top_dest <- filtered_data() %>%
      group_by(Nama_Destinasi) %>%
      summarise(Total_pengunjung = sum(Total_Pengunjung, na.rm = TRUE),
                Mancanegara = sum(Pengunjung_Mancanegara, na.rm = TRUE),
                Lokal = sum(Pengunjung_Nusantara, na.rm = TRUE)) %>%
      arrange(desc(Total_pengunjung)) %>%
      slice_head(n = 10)
    
    stacked_data <- top_dest %>%
      tidyr::pivot_longer(cols = c(Mancanegara, Lokal), names_to = "Kategori", values_to = "Jumlah")
    
    ggplot(stacked_data, aes(x = reorder(Nama_Destinasi, Jumlah), y = Jumlah, fill = Kategori)) +
      geom_bar(stat = "identity") +
      labs(title = "", x = "Destinasi", y = "Jumlah Pengunjung") +
      scale_fill_manual(values = c("Mancanegara" = "blue", "Lokal" = "green")) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
  
  # Output Donut Chart
  output$donut_chart <- renderPlot({
    donut_data <- filtered_data() %>%
      group_by(Provinsi) %>%
      summarise(jumlah_pengunjung = sum(Total_Pengunjung, na.rm = TRUE)) %>%
      arrange(desc(jumlah_pengunjung)) %>%
      mutate(Percentage = jumlah_pengunjung / sum(jumlah_pengunjung) * 100)
    
    ggplot(donut_data, aes(x = 2, y = jumlah_pengunjung, fill = Provinsi)) +
      geom_bar(stat = "identity", width = 1, color = "white") +
      coord_polar(theta = "y") +
      xlim(0.5, 2.5) +
      labs(title = "", fill = "Provinsi") +
      theme_void() +
      theme(legend.position = "right", plot.title = element_text(hjust = 0.5, size = 16, face = "bold")) +
      geom_text(aes(label = paste0(round(Percentage, 1), "%")), position = position_stack(vjust = 0.5), size = 4, color = "white")
  })
  
  # Output Peta (Leaflet)
  output$destination_map <- renderLeaflet({
    map_data <- filtered_data() %>%
      group_by(Nama_Kota, Latitude, Longitude) %>%
      summarise(Total_Pengunjung = sum(Total_Pengunjung, na.rm = TRUE), .groups = "drop")
    
    leaflet(map_data) %>%
      addProviderTiles(providers$OpenStreetMap) %>%
      addCircleMarkers(lng = ~Longitude, lat = ~Latitude,
                       popup = ~paste("<strong>Kota: </strong>", Nama_Kota, "<br><strong>Total Pengunjung: </strong>", formatC(Total_Pengunjung, format = "d", big.mark = ",")),
                       radius = ~sqrt(Total_Pengunjung) / 50,
                       color = ~ifelse(Total_Pengunjung >= 1e+06, "blue", "red"),
                       fillOpacity = 0.7)
  })
}

# Jalankan aplikasi
shinyApp(ui = ui, server = server)