library(shiny)
library(plotly)
library(DT)
library(readxl)
library(dplyr)

# =========================
# MEMBACA DATA
# =========================

weather <- read_excel("tugas3.xlsx")

# Kolom yang seharusnya numerik
numeric_columns <- c(
  "MinTemp",
  "MaxTemp",
  "Rainfall",
  "Evaporation",
  "Sunshine",
  "WindGustSpeed",
  "WindSpeed9am",
  "WindSpeed3pm",
  "Humidity9am",
  "Humidity3pm",
  "Pressure9am",
  "Pressure3pm",
  "Cloud9am",
  "Cloud3pm",
  "Temp9am",
  "Temp3pm",
  "RISK_MM"
)

numeric_columns <- intersect(
  numeric_columns,
  names(weather)
)

weather[numeric_columns] <- lapply(
  weather[numeric_columns],
  function(x) {
    suppressWarnings(
      as.numeric(trimws(x))
    )
  }
)
# Variabel numerik
numeric_vars <- names(weather)[
  sapply(weather, is.numeric)
]

# Variabel kategorikal
categorical_vars <- names(weather)[
  sapply(weather, function(x) {
    is.character(x) || is.factor(x)
  })
]

# =========================
# UI
# =========================

ui <- fluidPage(
  titlePanel("Interactive Weather Data Visualization Using Shiny"),
  p("Aplikasi untuk eksplorasi data cuaca menggunakan Scatter Plot, Line Plot, Bar Plot, dan Tabel Data."
  ),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "plotType",
        "Pilih Jenis Visualisasi",
        choices = c(
          "Scatter Plot",
          "Line Plot",
          "Bar Plot",
          "Tabel Data"
        )
      ),
      conditionalPanel(
        condition = "input.plotType == 'Scatter Plot'",
        selectInput(
          "xvar",
          "Variabel X",
          choices = numeric_vars
        ),
        selectInput(
          "yvar",
          "Variabel Y",
          choices = numeric_vars,
          selected = numeric_vars[2]
        )
      ),
      conditionalPanel(
        condition = "input.plotType == 'Line Plot'",
        selectInput(
          "linevar",
          "Pilih Variabel",
          choices = numeric_vars,
          selected = numeric_vars[1]
        )
      ),
      conditionalPanel(
        condition = "input.plotType == 'Bar Plot'",
        selectInput(
          "catvar",
          "Variabel Kategorikal",
          choices = categorical_vars
        )
      )
    ),
    mainPanel(
      verbatimTextOutput("analysis"),
      conditionalPanel(
        condition = "input.plotType != 'Tabel Data'",
        plotlyOutput("plot")
      ),
      conditionalPanel(
        condition = "input.plotType == 'Tabel Data'",
        DTOutput("table")
      )
    )
  )
)

# =========================
# SERVER
# =========================

server <- function(input, output) {
  output$analysis <- renderPrint({
    if (input$plotType == "Scatter Plot") {
      corr <- cor(
        weather[[input$xvar]],
        weather[[input$yvar]],
        use = "complete.obs"
      )

      cat("=== HASIL ANALISIS ===\n\n")

      cat(
        "Korelasi antara",
        input$xvar,
        "dan",
        input$yvar,
        "=",
        round(corr, 3),
        "\n\n"
      )

      if (abs(corr) > 0.7) {
        cat("Interpretasi: Hubungan kuat\n")
      } else if (abs(corr) > 0.4) {
        cat("Interpretasi: Hubungan sedang\n")
      } else {
        cat("Interpretasi: Hubungan lemah\n")
      }
    } else if (input$plotType == "Line Plot") {
      cat("=== RINGKASAN STATISTIK ===\n\n")

      print(
        summary(
          weather[[input$linevar]]
        )
      )
    } else if (input$plotType == "Bar Plot") {
      cat("=== DISTRIBUSI DATA ===\n\n")

      print(
        table(
          weather[[input$catvar]]
        )
      )
    }
  })

  output$plot <- renderPlotly({
    # =====================
    # SCATTER PLOT
    # =====================

    if (input$plotType == "Scatter Plot") {
      data_plot <- weather %>%
        filter(
          !is.na(.data[[input$xvar]]),
          !is.na(.data[[input$yvar]])
        )

      p <- plot_ly(
        data = data_plot,
        x = ~ get(input$xvar),
        y = ~ get(input$yvar),
        color = ~RainToday,
        text = ~ paste(
          "RainToday :", RainToday,
          "<br>",
          input$xvar,
          ":",
          get(input$xvar),
          "<br>",
          input$yvar,
          ":",
          get(input$yvar)
        ),
        hoverinfo = "text",
        # colors = c("#3498db", "#e74c3c"),
        type = "scatter",
        mode = "markers"
      ) %>%
        layout(
          title = paste(
            "Scatter Plot:",
            input$yvar,
            "vs",
            input$xvar
          ),
          xaxis = list(title = input$xvar),
          yaxis = list(title = input$yvar)
        )


      return(p)
    }

    # =====================
    # LINE PLOT
    # =====================

    if (input$plotType == "Line Plot") {
      data_plot <- weather %>%
        filter(
          !is.na(.data[[input$linevar]])
        )

      data_plot$Observation <- 1:nrow(data_plot)

      p <- plot_ly(
        data = data_plot,
        x = ~Observation,
        y = ~ get(input$linevar),
        line = list(
          width = 3
        ),
        type = "scatter",
        mode = "lines"
      ) %>%
        layout(
          title = paste(
            "Line Plot:",
            input$linevar
          ),
          xaxis = list(
            title = "Observation"
          ),
          yaxis = list(
            title = input$linevar
          )
        )

      return(p)
    }

    # =====================
    # BAR PLOT
    # =====================

    if (input$plotType == "Bar Plot") {
      bar_data <- weather %>%
        count(.data[[input$catvar]])

      names(bar_data) <- c(
        "Kategori",
        "Jumlah"
      )

      p <- plot_ly(
        data = bar_data,
        x = ~Kategori,
        y = ~Jumlah,
        color = ~Kategori,
        type = "bar"
      ) %>%
        layout(
          title = paste(
            "Distribusi",
            input$catvar
          ),
          xaxis = list(title = input$catvar),
          yaxis = list(title = "Frekuensi")
        )

      return(p)
    }
  })

  # =====================
  # DATA TABLE
  # =====================

  output$table <- renderDT({
    datatable(
      weather,
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
}

# =========================
# MENJALANKAN APP
# =========================

shinyApp(
  ui = ui,
  server = server
)
