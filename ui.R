library(shiny)
library(shinydashboard)
library(shinyjs)
library(plotly)
library(DT)
library(data.table)
library(arcMS)

options(shiny.port = 5424)

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "UNIFI Spectra Viewer"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Connection", tabName = "connect", icon = icon("plug")),
      menuItem("Chromatograms", tabName = "chromplot", icon = icon("chart-line")),
      menuItem("MS Spectra", tabName = "msplot", icon = icon("chart-bar"))
    )
  ),
  dashboardBody(
    useShinyjs(),
    tabItems(

      # ---- Connection tab ----
      tabItem(
        tabName = "connect",
        fluidRow(
          box(
            width = 12, title = "Connect to UNIFI API", status = "primary",
            fluidRow(
              column(6,
                textInput("identity_url",
                  "Identity URL",
                  value = "http://localhost:50333/identity/connect/token"
                ),
                textInput("api_host_url",
                  "API Host URL",
                  value = "http://localhost:50034/unifi/v1"
                )
              ),
              column(6,
                textInput("username", "Username", value = "administrator"),
                passwordInput("password", "Password", value = "administrator")
              )
            ),
            actionButton("btn_connect", "Connect", icon = icon("plug"),
              class = "btn-primary"
            ),
            htmlOutput("connection_status", inline = TRUE)
          )
        ),
        fluidRow(
          box(
            width = 12, title = "Browse Folders", status = "primary",
            collapsible = TRUE,
            actionButton("btn_load_folders", "Load Folders", icon = icon("folder-open")),
            DTOutput("folders_table"),
            hr(),
            h4("Analyses in selected folder"),
            DTOutput("analyses_table"),
            hr(),
            h4("Samples in selected analysis"),
            DTOutput("samples_table")
          )
        )
      ),

      # ---- Chromatograms tab ----
      tabItem(
        tabName = "chromplot",
        fluidRow(
          box(
            width = 3, title = "Chromatogram selection", status = "primary",
            collapsible = TRUE,
            selectInput("chrom_sample", "Select sample", choices = ""),
            selectInput("chrom_id", "Select chromatogram", choices = "")
          ),
          box(
            width = 9, title = "Chromatogram", status = "primary",
            plotlyOutput("chrom_plot", height = "400px")
          )
        )
      ),

      # ---- MS Spectra tab ----
      tabItem(
        tabName = "msplot",
        fluidRow(
          column(
            width = 3,
            box(
              width = 12, title = "Spectrum parameters", status = "primary",
              collapsible = TRUE,
              selectInput("ms_sample", "Select sample", choices = ""),
              sliderInput("rt_tolerance", "RT tolerance (± seconds)",
                min = 0, max = 0.2, value = 0.05, step = 0.005
              ),
              checkboxInput("use_ims", "Filter with IMS", value = TRUE),
              checkboxInput("combine_scans", "Combine RT scans", value = TRUE),
              sliderInput("dt_tolerance", "DT tolerance (bins)",
                min = 1, max = 20, value = 1, step = 1
              ),
              checkboxInput("combine_bins", "Combine DT bins", value = FALSE),
              hr(),
              checkboxInput("centroid", "Centroidize spectra", value = FALSE),
              conditionalPanel(
                condition = "input.centroid == true",
                sliderInput("mz_window", "Centroid window (\u00b1 Da)",
                  min = 0.001, max = 0.05, value = 0.01, step = 0.001
                )
              ),
              hr(),
              h5("Spectrum info"),
              p("Scan count: ", textOutput("scan_count", inline = TRUE)),
              p("Best aligned bin: ", textOutput("best_bin_text", inline = TRUE)),
              p("Raw bin (from convertdrifttimetobin): ", textOutput("raw_bin_text", inline = TRUE)),
              p("Aligned DT at best bin: ", textOutput("best_dt_text", inline = TRUE))
            )
          ),
          column(
            width = 9,
            box(
              width = 12, title = "Components", status = "primary",
              collapsible = TRUE,
              DTOutput("components_table")
            ),
            box(
              width = 12, title = "MS Spectra", status = "primary",
              p(
                "Selected: RT = ",
                textOutput("sel_rt", inline = TRUE),
                textOutput("sel_rt_range", inline = TRUE),
                " ; DT = ",
                textOutput("sel_dt", inline = TRUE),
                textOutput("sel_dt_range", inline = TRUE),
                " ; m/z = ",
                textOutput("sel_mz", inline = TRUE)
              ),
              h4("Low energy (MS1)"),
              plotlyOutput("ms_plot_low", height = "350px"),
              h4("High energy (MS2)"),
              plotlyOutput("ms_plot_high", height = "350px")
            ),
            box(
              width = 12, title = "Peak Tables", status = "primary",
              collapsible = TRUE,
              h4("Low energy"),
              DTOutput("peak_table_low"),
              h4("High energy"),
              DTOutput("peak_table_high")
            )
          )
        )
      )
    ) # end tabItems
  ) # end dashboardBody
)
