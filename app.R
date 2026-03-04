# Shiny app for the ecotourism GSoC Medium Test
# The task: display a map of Australia, menu to select one organism,
# show occurrence locations.
#
# Data exploration notes:
# - data(package = "ecotourism") shows four organism datasets:
#   glowworms, gouldian_finch, manta_rays, orchids
# - All four have obs_lat, obs_lon, date, sci_name columns
# - Multiple species per organism group (e.g. orchids has many sci_name values)
# - The menu selects by organism group, not individual species,
#   to match the task wording "one of the organisms in the current package"

library(shiny)
library(leaflet)
library(dplyr)
library(ecotourism)

data(glowworms)
data(gouldian_finch)
data(manta_rays)
data(orchids)

# Combine all four into one table with a group label
all_organisms <- bind_rows(
  glowworms      |> mutate(organism = "Glowworms"),
  gouldian_finch |> mutate(organism = "Gouldian Finch"),
  manta_rays     |> mutate(organism = "Manta Rays"),
  orchids        |> mutate(organism = "Orchids")
) |>
  filter(!is.na(obs_lat), !is.na(obs_lon))

organism_choices <- c("Glowworms", "Gouldian Finch", "Manta Rays", "Orchids")

# --- UI ---
ui <- fluidPage(
  titlePanel("Australian Wildlife Occurrence Map"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        inputId  = "organism",
        label    = "Select organism:",
        choices  = organism_choices,
        selected = "Glowworms"
      ),
      hr(),
      textOutput("sighting_count"),
      br(),
      textOutput("sci_names")
    ),
    mainPanel(
      leafletOutput("map", height = "600px")
    )
  )
)

# --- Server ---
server <- function(input, output, session) {

  filtered <- reactive({
    all_organisms |> filter(organism == input$organism)
  })

  output$sighting_count <- renderText({
    paste("Total sightings:", nrow(filtered()))
  })

  output$sci_names <- renderText({
    names <- paste(sort(unique(filtered()$sci_name)), collapse = ", ")
    paste("Species:", names)
  })

  # Base map — rendered once, centered on Australia
  output$map <- renderLeaflet({
    leaflet() |>
      addTiles() |>
      setView(lng = 134, lat = -28, zoom = 4)
  })

  # Update markers only when organism changes — preserves zoom/pan state
  observe({
    leafletProxy("map") |>
      clearMarkers() |>
      addCircleMarkers(
        data        = filtered(),
        lng         = ~obs_lon,
        lat         = ~obs_lat,
        radius      = 5,
        color       = "#e63946",
        fillOpacity = 0.7,
        stroke      = FALSE,
        popup       = ~paste0(
          "<b>", sci_name, "</b><br>",
          "Date: ", date, "<br>",
          "State: ", obs_state
        )
      )
  })
}

shinyApp(ui = ui, server = server)
