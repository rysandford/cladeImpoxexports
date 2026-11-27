library(shiny)
library(dplyr)
library(networkD3)
library(rio)
library(base64enc)
library(dplyr)


df <- import("data_latest.csv") %>%
  mutate(
    # Ensure date is a real Date object
    date = as.Date(date),
    
    place_of_origin = recode(
      place_of_origin,
      # OLD = NEW
      "Link to travellers from Central Africa" = "East & Central Africa",
      "Africa" = "East & Central Africa",
      "East Central Africa" = "East & Central Africa",
      "Central Africa" = "East & Central Africa",
      "East Africa" = "East & Central Africa",
      "Viet Nam" = "Vietnam",
      "Mali; Republic of Congo" = "Mali & ROC",
      "Neighbouring country with confirmed mpox cases" = "Other",
      "United States of America" = "United States"
    )
  )

# Define slider bounds from the data
min_date <- min(df$date, na.rm = TRUE)
max_date <- max(df$date, na.rm = TRUE)


ui <- fluidPage(
  titlePanel("Global Clade Ib MPXV Transmission — WHO data"),
  tags$div(class = "watermark", "  "),
  sidebarLayout(
    sidebarPanel(
      sliderInput(
        "range",
        "Range:",
        min = min_date,
        max = max_date,
        value = c(min_date,max_date),
        timeFormat = "%Y-%m-%d"
      ),
      helpText("Flows aggregate by Place of origin → Country case detected.")
    ),
    mainPanel(
      sankeyNetworkOutput("sankey", height = "650px")
    )
  ),
  
  tags$hr(),
  
  tags$div(
    style = "font-size: 0.85em; color: #555; text-align: center; padding: 8px;",
    "Disclaimer: Data are sourced from the World Health Organization (WHO) public MPXV dashboard (https://worldhealthorg.shinyapps.io/mpx_global/). ",
    "This application is independently developed for public health surveillance of clade IbMPXV and does not ",
    "reflect the views, policies, or positions of WHO."
  ),
  
  tags$style(HTML("
  .watermark {
    position: fixed;
    top: 50%;
    left: 50%;
    transform: translate(-50%, -50%) rotate(-30deg);
    font-size: 80px;
    color: rgba(150, 150, 150, 0.15);
    z-index: 9999;
    pointer-events: none;
    user-select: none;
    white-space: nowrap;
  }
"))
)

server <- function(input, output, session) {
  
  df_filtered <- reactive({
    req(input$range)
    
    df %>%
      filter(!is.na(date)) %>%
      filter(date >= input$range[1], date <= input$range[2])
  })
  
  sankey_data <- reactive({
    d <- df_filtered() %>%
      filter(!is.na(place_of_origin), !is.na(country_case_detected))
    
    validate(
      need(nrow(d) > 0, "No rows available for the selected date range.")
    )
    
    links_raw <- d %>%
      count(place_of_origin, country_case_detected, name = "value")
    
    nodes <- data.frame(
      name = unique(c(links_raw$place_of_origin, links_raw$country_case_detected)),
      stringsAsFactors = FALSE
    )
    
    links <- links_raw %>%
      mutate(
        source = match(place_of_origin, nodes$name) - 1,
        target = match(country_case_detected, nodes$name) - 1
      ) %>%
      select(source, target, value)
    
    list(links = links, nodes = nodes)
    
    
  })
  
  
  
  output$sankey <- renderSankeyNetwork({
    sd <- sankey_data()
    sankeyNetwork(
      Links = sd$links,
      Nodes = sd$nodes,
      Source = "source",
      Target = "target",
      Value  = "value",
      units = "cases",
      NodeID = "name",
      fontSize = 11,
      nodeWidth = 45
    )
  })
}

shinyApp(ui, server)
