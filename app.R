

#```{r install and load packages}
#install.packages(c(
#  "shiny",
# "shinydashboard",
#"tidyverse",
#  "plotly",
# "sf",
#  "tigris",
# "DT",
#  "scales"
#))

#install.packages(c(
# "shinylive", "httpuv"
#))

library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(sf)
library(tigris)
library(DT)
library(scales)
library(shinylive)
library(httpuv)

options(tigris_use_cache = TRUE)

#```

#```{r user interface}

#dash_data <- read.csv("~/Desktop/rshiny_sample.csv")


# ============================================================
# USER INTERFACE
# ============================================================

ui <- dashboardPage(
  
  dashboardHeader(
    title = "Michigan HPAI Animal Sample Dashboard"
  ),
  
  dashboardSidebar(
    
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard",
               icon = icon("chart-bar")),
      menuItem("Data Table", tabName = "data",
               icon = icon("table"))
    ),
    
    hr(),
    
    fileInput(
      "file",
      "Upload CSV File",
      accept = ".csv"
    ),
    
    uiOutput("species_filter"),
    
    uiOutput("county_filter"),
    
    uiOutput("sample_filter")
    
  ),
  
  dashboardBody(
    
    tabItems(
      
      # ------------------------------------------------------
      # DASHBOARD TAB
      # ------------------------------------------------------
      
      tabItem(
        tabName = "dashboard",
        
        fluidRow(
          
          valueBoxOutput("total_species"),
          valueBoxOutput("total_nasal"),
          valueBoxOutput("total_rectal"),
          valueBoxOutput("total_blood")
          
        ),
        
        fluidRow(
          
          box(
            title = "Number of Samples by Species",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            plotlyOutput("species_plot",
                         height = "450px")
          )
          
        ),
        
        fluidRow(
          
          box(
            title = "Michigan County Sample Distribution",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            
            plotlyOutput("county_map",
                         height = "650px")
          )
          
        )
        
      ),
      
      # ------------------------------------------------------
      # DATA TABLE TAB
      # ------------------------------------------------------
      
      tabItem(
        tabName = "data",
        
        box(
          title = "Uploaded Sample Data",
          status = "primary",
          solidHeader = TRUE,
          width = 12,
          
          DTOutput("data_table")
        )
        
      )
      
    )
  )
)


# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  # ----------------------------------------------------------
  # READ CSV FILE
  # ----------------------------------------------------------
  
  sample_data <- reactive({
    
    req(input$file)
    
    data <- read.csv(
      input$file$datapath,
      stringsAsFactors = FALSE
    )
    
    # Check required columns
    
    required_columns <- c(
      "Species",
      "County",
      "Nasal",
      "Rectal",
      "Blood"
    )
    
    validate(
      need(
        all(required_columns %in% names(data)),
        "CSV must contain Species, County, Nasal, Rectal, and Blood columns."
      )
    )
    
    data <- data %>%
      mutate(
        Species = as.character(Species),
        County = str_to_title(str_trim(County)),
        Nasal = as.numeric(Nasal),
        Rectal = as.numeric(Rectal),
        Blood = as.numeric(Blood)
      )
    
    validate(
      need(
        !anyNA(data[, required_columns]),
        "Missing or invalid values detected. Check your CSV file."
      )
    )
    
    data
    
  })
  
  
  # ----------------------------------------------------------
  # SPECIES FILTER
  # ----------------------------------------------------------
  
  output$species_filter <- renderUI({
    
    req(sample_data())
    
    selectInput(
      "species",
      "Filter by Species",
      choices = c(
        "All Species",
        sort(unique(sample_data()$Species))
      ),
      selected = "All Species"
    )
    
  })
  
  # ----------------------------------------------------------
  # COUNTY FILTER
  # ----------------------------------------------------------
  
  output$county_filter <- renderUI({
    
    req(sample_data())
    
    selectInput(
      "county",
      "Filter by Michigan County",
      choices = c(
        "All Counties",
        sort(unique(sample_data()$County))
      ),
      selected = "All Counties"
    )
    
  })
  
  # ----------------------------------------------------------
  # SAMPLE TYPE FILTER
  # ----------------------------------------------------------
  
  output$sample_filter <- renderUI({
    
    selectInput(
      "sample_type",
      "Filter by Sample Type",
      choices = c(
        "All Samples",
        "Nasal",
        "Rectal",
        "Blood"
      ),
      selected = "All Samples"
    )
    
  })
  
  
  
  # ----------------------------------------------------------
  # FILTER DATA BY SPECIES AND COUNTY
  # ----------------------------------------------------------
  
  filtered_data <- reactive({
    
    data <- sample_data()
    
    # Filter by species
    
    if (!is.null(input$species) &&
        input$species != "All Species") {
      
      data <- data %>%
        filter(Species == input$species)
      
    }
    
    # Filter by county
    
    if (!is.null(input$county) &&
        input$county != "All Counties") {
      
      data <- data %>%
        filter(County == input$county)
      
    }
    
    data
    
  })
  
  
  
  # ----------------------------------------------------------
  # SUMMARY STATISTICS
  # ----------------------------------------------------------
  
  output$total_species <- renderValueBox({
    
    req(filtered_data())
    
    valueBox(
      value = n_distinct(filtered_data()$Species),
      subtitle = "Animal Species",
      icon = icon("paw"),
      color = "blue"
    )
    
  })
  
  
  output$total_nasal <- renderValueBox({
    
    valueBox(
      value = comma(sum(filtered_data()$Nasal)),
      subtitle = "Total Nasal Samples",
      icon = icon("vial"),
      color = "aqua"
    )
    
  })
  
  
  output$total_rectal <- renderValueBox({
    
    valueBox(
      value = comma(sum(filtered_data()$Rectal)),
      subtitle = "Total Rectal Samples",
      icon = icon("vial"),
      color = "green"
    )
    
  })
  
  
  output$total_blood <- renderValueBox({
    
    valueBox(
      value = comma(sum(filtered_data()$Blood)),
      subtitle = "Total Blood Samples",
      icon = icon("tint"),
      color = "purple"
    )
    
  })
  
  
  # ----------------------------------------------------------
  # SPECIES SAMPLE HISTOGRAM / BAR CHART
  # ----------------------------------------------------------
  
  output$species_plot <- renderPlotly({
    
    data <- filtered_data()
    
    # Convert sample columns into long format
    
    plot_data <- data %>%
      pivot_longer(
        cols = c(Nasal, Rectal, Blood),
        names_to = "Sample_Type",
        values_to = "Number_of_Samples"
      )
    
    # Apply sample type filter
    
    if (!is.null(input$sample_type) &&
        input$sample_type != "All Samples") {
      
      plot_data <- plot_data %>%
        filter(Sample_Type == input$sample_type)
      
    }
    
    # Summarize samples by species and sample type
    
    plot_data <- plot_data %>%
      group_by(Species, Sample_Type) %>%
      summarise(
        Total_Samples = sum(Number_of_Samples),
        .groups = "drop"
      )
    
    p <- ggplot(
      plot_data,
      aes(
        x = Species,
        y = Total_Samples,
        fill = Sample_Type,
        text = paste(
          "Species:", Species,
          "<br>Sample Type:", Sample_Type,
          "<br>Total Samples:", Total_Samples
        )
      )
    ) +
      
      geom_col(position = "dodge") +
      
      labs(
        title = "Animal Samples by Species",
        x = "Animal Species",
        y = "Number of Samples",
        fill = "Sample Type"
      ) +
      
      scale_fill_manual(
        values = c(
          "Nasal" = "#3498DB",
          "Rectal" = "#2ECC71",
          "Blood" = "#E74C3C"
        )
      ) +
      
      theme_minimal() +
      
      theme(
        axis.text.x = element_text(
          angle = 45,
          hjust = 1
        ),
        plot.title = element_text(
          face = "bold",
          size = 16
        )
      )
    
    ggplotly(p, tooltip = "text")
    
  })
  
  
  # ----------------------------------------------------------
  # INTERACTIVE MICHIGAN COUNTY MAP
  # ----------------------------------------------------------
  
  output$county_map <- renderPlotly({
    
    data <- sample_data()
    
    # Calculate total samples by county
    
    county_data <- data %>%
      group_by(County) %>%
      summarise(
        Total_Samples = sum(Nasal + Rectal + Blood),
        .groups = "drop"
      )
    
    # Download Michigan county boundaries
    
    michigan_counties <- counties(
      state = "MI",
      cb = TRUE,
      class = "sf"
    )
    
    # Join sample data to county map
    
    map_data <- michigan_counties %>%
      left_join(
        county_data,
        by = c("NAME" = "County")
      ) %>%
      mutate(
        Total_Samples = replace_na(Total_Samples, 0),
        Selected = ifelse(
          !is.null(input$county) &&
            input$county != "All Counties",
          NAME == input$county,
          FALSE
        )
      )
    
    # Create map
    
    p <- ggplot(map_data) +
      
      geom_sf(
        aes(
          fill = Total_Samples,
          key = NAME,
          text = paste0(
            "County: ", NAME,
            "<br>Total Samples: ",
            Total_Samples,
            "<br>Click to filter dashboard"
          )
        ),
        color = "white",
        linewidth = 0.4
      ) +
      
      scale_fill_gradient(
        low = "#FEE8C8",
        high = "#E34A33",
        name = "Total Samples"
      ) +
      
      labs(
        title = "Animal Sample Distribution Across Michigan Counties",
        subtitle = "Click a county to filter the dashboard"
      ) +
      
      theme_void() +
      
      theme(
        plot.title = element_text(
          face = "bold",
          size = 16,
          hjust = 0.5
        ),
        plot.subtitle = element_text(
          size = 11,
          hjust = 0.5
        ),
        legend.position = "right"
      )
    
    ggplotly(
      p,
      tooltip = "text",
      source = "county_map"
    ) %>%
      
      layout(
        clickmode = "event"
      ) %>%
      
      event_register("plotly_click")
    
  })
  
  
  # ----------------------------------------------------------
  # DETECT COUNTY MAP CLICKS
  # ----------------------------------------------------------
  
  observeEvent(
    
    event_data(
      "plotly_click",
      source = "county_map"
    ),
    
    {
      
      clicked_county <- event_data(
        "plotly_click",
        source = "county_map"
      )
      
      req(clicked_county)
      
      county_name <- clicked_county$key[1]
      
      if (!is.null(county_name)) {
        
        updateSelectInput(
          session,
          "county",
          selected = county_name
        )
        
      }
      
    }
    
  )
  
  
  
  # ----------------------------------------------------------
  # DATA TABLE
  # ----------------------------------------------------------
  
  output$data_table <- renderDT({
    
    datatable(
      filtered_data(),
      options = list(
        pageLength = 15,
        scrollX = TRUE
      ),
      rownames = FALSE
    )
    
  })
  
}


# ============================================================
# RUN APPLICATION
# ============================================================

shinyApp(
  ui = ui,
  server = server
)






#```
