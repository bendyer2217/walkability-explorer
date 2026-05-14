library(shiny)
library(data.table)
library(dplyr)
library(tidyverse)
library(leaflet)
library(tigris)
library(sf)
library(tidycensus)
library(scales)
library(stringr)

# ── data ──────────────────────────────────────────────────────────────────────

# 1. load EPA walkability data
walk <- fread("data/epa_walkability.csv")

# 2. load CDC PLACES data (only columns we need to avoid unknown type errors)
cdc <- fread(
  "data/cdc_places.csv",
  select = c("LocationID", "MeasureId", "Data_Value_Type", "Data_Value")
)

# 3. load stadiums
stadiums <- fread("data/stadiums.csv") %>%
  filter(!is.na(Lat), !is.na(Long))

# 4. load museums (three files, bind together)
museums <- rbind(
  fread("data/MuseumFile2018_File1_Nulls.csv"),
  fread("data/MuseumFile2018_File2_Nulls.csv"),
  fread("data/MuseumFile2018_File3_Nulls.csv"),
  fill = TRUE
)

# 5. load regional price parities
rpp <- fread("data/rpp.csv", skip = 3) %>%
  rename(geo_fips = GeoFIPS, geo_name = GeoName, rpp = `2024`) %>%
  filter(geo_fips > 999) %>%
  mutate(
    cbsa_clean   = str_trim(str_remove_all(geo_name, "\\(Metropolitan Statistical Area\\)|Metropolitan Statistical Area")),
    display_name = str_extract(cbsa_clean, "^[^-,]+") %>% str_trim()
  ) %>%
  group_by(display_name) %>%
  slice_max(rpp, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(display_name, rpp)

# 6. load county business patterns
cbp <- fread("data/cbp.txt")

# 7. convert CDC types explicitly
cdc <- cdc %>%
  mutate(
    LocationID = as.integer(LocationID),
    Data_Value = as.numeric(Data_Value)
  )

# 8. filter for depression prevalence
depression <- cdc %>%
  filter(
    MeasureId       == "DEPRESSION",
    Data_Value_Type == "Crude prevalence"
  ) %>%
  mutate(county_fips = sprintf("%05d", LocationID)) %>%
  select(county_fips, depression_rate = Data_Value)

# 9. load median household income from Census ACS
census_api_key("46acaa486e4ff192497d0bdb90d56e4e333b0f9d")  # replace with your key, never share publicly

income <- get_acs(
  geography = "county",
  variables = "B19013_001",
  year      = 2020,
  survey    = "acs5"
) %>%
  select(
    county_fips   = GEOID,
    median_income = estimate
  )

# 10. count museums per county
museum_counts <- museums %>%
  filter(!is.na(FIPSST), !is.na(FIPSCO)) %>%
  mutate(county_fips = sprintf("%02d%03d", as.integer(FIPSST), as.integer(FIPSCO))) %>%
  group_by(county_fips) %>%
  summarise(n_museums = n(), .groups = "drop")

# 11. count restaurants and bars per county
food_drink <- cbp %>%
  filter(naics %in% c("722511", "722513", "722410")) %>%
  mutate(county_fips = sprintf("%02d%03d", as.integer(fipstate), as.integer(fipscty))) %>%
  group_by(county_fips) %>%
  summarise(
    n_restaurants = sum(est[naics %in% c("722511", "722513")], na.rm = TRUE),
    n_bars        = sum(est[naics == "722410"], na.rm = TRUE),
    n_food_drink  = sum(est, na.rm = TRUE),
    .groups       = "drop"
  )

# 12. aggregate walkability and employment mix by county
walk_county <- walk %>%
  mutate(
    TotPop      = as.numeric(TotPop),
    county_fips = sprintf("%02d%03d", as.integer(STATEFP), as.integer(COUNTYFP))
  ) %>%
  group_by(county_fips) %>%
  summarise(
    walkability  = weighted.mean(NatWalkInd, TotPop, na.rm = TRUE),
    population   = sum(TotPop, na.rm = TRUE),
    transit_rank = weighted.mean(D4A_Ranked, TotPop, na.rm = TRUE),
    grid_rank    = weighted.mean(D3B_Ranked, TotPop, na.rm = TRUE),
    E5_Ent       = sum(E5_Ent, na.rm = TRUE),  # entertainment employment
    TotEmp       = sum(TotEmp, na.rm = TRUE),
    cbsa_name    = first(CBSA_Name),
    .groups      = "drop"
  ) %>%
  mutate(
    pct_ent        = E5_Ent / TotEmp,  # entertainment employment proxy
    is_metro       = cbsa_name != "",
    mobility_score = 0.6 * transit_rank + 0.4 * grid_rank
  )

# 13. spatial join stadiums to counties
stadiums_sf <- stadiums %>%
  st_as_sf(coords = c("Long", "Lat"), crs = 4326)

counties_for_join <- counties(cb = TRUE, resolution = "20m", year = 2020) %>%
  st_transform(crs = 4326)

stadium_counts <- stadiums_sf %>%
  st_join(counties_for_join, join = st_within) %>%
  st_drop_geometry() %>%
  mutate(county_fips = paste0(STATEFP, COUNTYFP)) %>%
  group_by(county_fips) %>%
  summarise(n_stadiums = n(), .groups = "drop")

# 14. merge all datasets
analysis_data <- walk_county %>%
  left_join(depression,     by = "county_fips") %>%  # left join keeps all counties
  left_join(income,         by = "county_fips") %>%
  left_join(food_drink,     by = "county_fips") %>%
  left_join(museum_counts,  by = "county_fips") %>%
  left_join(stadium_counts, by = "county_fips") %>%
  filter(population > 0) %>%
  replace_na(list(
    n_restaurants = 0,
    n_bars        = 0,
    n_food_drink  = 0,
    n_museums     = 0,
    n_stadiums    = 0
  ))

# 15. add derived columns, per capita rates, and county-level archetype scores
analysis_data <- analysis_data %>%
  mutate(
    walk_quartile          = ntile(walkability, 4),
    mobility_quartile      = ntile(mobility_score, 4),
    depression_quartile    = factor(ntile(depression_rate, 4),
                                    labels = c("Low", "Below Avg", "Above Avg", "High")),
    restaurants_per_capita = n_restaurants / (population / 10000),
    bars_per_capita        = n_bars        / (population / 10000),
    museums_per_capita     = n_museums     / (population / 10000),
    stadiums_per_capita    = n_stadiums    / (population / 10000),
    pop_category           = factor(
      case_when(
        population < 50000  ~ "Low",
        population < 200000 ~ "Medium",
        TRUE                ~ "High"
      ),
      levels = c("Low", "Medium", "High")
    )
  ) %>%
  mutate(
    # normalize walkability, mobility, depression across all counties 0-100
    score_walkability = round((walkability - min(walkability, na.rm = TRUE)) /
                                (max(walkability, na.rm = TRUE) - min(walkability, na.rm = TRUE)) * 100),
    score_mobility    = round((mobility_score - min(mobility_score, na.rm = TRUE)) /
                                (max(mobility_score, na.rm = TRUE) - min(mobility_score, na.rm = TRUE)) * 100),
    score_depression  = round(100 - ((depression_rate - min(depression_rate, na.rm = TRUE)) /
                                       (max(depression_rate, na.rm = TRUE) - min(depression_rate, na.rm = TRUE)) * 100)),
    
    # cap at 95th percentile within metro + population > 50k to prevent outlier compression
    score_restaurants = round(ifelse(is_metro,
                                     pmin(restaurants_per_capita,
                                          quantile(restaurants_per_capita[is_metro & population > 50000], 0.95, na.rm = TRUE)) /
                                       quantile(restaurants_per_capita[is_metro & population > 50000], 0.95, na.rm = TRUE) * 100,
                                     NA)),
    
    score_culture = round(ifelse(is_metro,
                                 pmin(pct_ent,
                                      quantile(pct_ent[is_metro & population > 50000], 0.95, na.rm = TRUE)) /
                                   quantile(pct_ent[is_metro & population > 50000], 0.95, na.rm = TRUE) * 100,
                                 NA))
  ) %>%
  mutate(
    # county-level archetype scores for map filter
    norm_walk     = (walkability - min(walkability, na.rm = TRUE)) /
      (max(walkability, na.rm = TRUE) - min(walkability, na.rm = TRUE)),
    norm_mobility = (mobility_score - min(mobility_score, na.rm = TRUE)) /
      (max(mobility_score, na.rm = TRUE) - min(mobility_score, na.rm = TRUE)),
    norm_rest     = replace_na(score_restaurants / 100, 0),
    norm_culture  = replace_na(score_culture / 100, 0),
    norm_stadiums = (stadiums_per_capita - min(stadiums_per_capita, na.rm = TRUE)) /
      (max(stadiums_per_capita, na.rm = TRUE) - min(stadiums_per_capita, na.rm = TRUE)),
    
    score_walker  = 0.50 * norm_walk    + 0.50 * norm_mobility,
    score_foodie  = 0.40 * norm_rest    + 0.30 * norm_walk      + 0.30 * norm_mobility,
    score_culture_map = 0.40 * norm_culture + 0.30 * norm_walk  + 0.30 * norm_mobility,
    score_sports  = 0.40 * norm_stadiums + 0.30 * norm_mobility + 0.30 * norm_walk,
    score_budget  = 0.70 * norm_walk    + 0.30 * norm_mobility  # budget uses walkability as cost proxy at county level
  )

# 16. aggregate to metro/CBSA level
metro_data <- analysis_data %>%
  filter(is_metro) %>%
  group_by(cbsa_name) %>%
  summarise(
    walkability            = weighted.mean(walkability, population, na.rm = TRUE),
    depression_rate        = weighted.mean(depression_rate, population, na.rm = TRUE),
    mobility_score         = weighted.mean(mobility_score, population, na.rm = TRUE),
    pct_ent                = weighted.mean(pct_ent, population, na.rm = TRUE),
    restaurants_per_capita = weighted.mean(restaurants_per_capita, population, na.rm = TRUE),
    bars_per_capita        = weighted.mean(bars_per_capita, population, na.rm = TRUE),
    museums_per_capita     = weighted.mean(museums_per_capita, population, na.rm = TRUE),
    stadiums_per_capita    = weighted.mean(stadiums_per_capita, population, na.rm = TRUE),
    population             = sum(population, na.rm = TRUE),
    .groups                = "drop"
  ) %>%
  mutate(
    display_name = str_extract(cbsa_name, "^[^-,]+") %>% str_trim()
  ) %>%
  left_join(rpp, by = "display_name") %>%
  mutate(
    score_affordability = round(100 - ((rpp - min(rpp, na.rm = TRUE)) /
                                         (max(rpp, na.rm = TRUE) - min(rpp, na.rm = TRUE)) * 100))
  ) %>%
  mutate(
    state_abbr   = str_extract(cbsa_name, "[A-Z]{2}(?=$|-)"),
    display_name = paste0(display_name, ", ", state_abbr)
  ) %>%
  mutate(
    # normalize for metro archetype scoring
    norm_walk        = (walkability - min(walkability, na.rm = TRUE)) /
      (max(walkability, na.rm = TRUE) - min(walkability, na.rm = TRUE)),
    norm_mobility    = (mobility_score - min(mobility_score, na.rm = TRUE)) /
      (max(mobility_score, na.rm = TRUE) - min(mobility_score, na.rm = TRUE)),
    norm_restaurants = (restaurants_per_capita - min(restaurants_per_capita, na.rm = TRUE)) /
      (max(restaurants_per_capita, na.rm = TRUE) - min(restaurants_per_capita, na.rm = TRUE)),
    norm_bars        = (bars_per_capita - min(bars_per_capita, na.rm = TRUE)) /
      (max(bars_per_capita, na.rm = TRUE) - min(bars_per_capita, na.rm = TRUE)),
    norm_culture     = (pct_ent - min(pct_ent, na.rm = TRUE)) /
      (max(pct_ent, na.rm = TRUE) - min(pct_ent, na.rm = TRUE)),
    norm_stadiums    = (stadiums_per_capita - min(stadiums_per_capita, na.rm = TRUE)) /
      (max(stadiums_per_capita, na.rm = TRUE) - min(stadiums_per_capita, na.rm = TRUE)),
    norm_rpp_inv     = 1 - ((rpp - min(rpp, na.rm = TRUE)) /
                              (max(rpp, na.rm = TRUE) - min(rpp, na.rm = TRUE))),
    
    # metro archetype scores
    score_walker  = 0.50 * norm_walk        + 0.50 * norm_mobility,
    score_foodie  = 0.40 * norm_restaurants + 0.30 * norm_bars     + 0.30 * norm_walk,
    score_culture = 0.40 * norm_culture     + 0.30 * norm_walk     + 0.30 * norm_mobility,
    score_sports  = 0.40 * norm_stadiums    + 0.30 * norm_mobility + 0.30 * norm_walk,
    score_budget  = 0.50 * norm_rpp_inv     + 0.30 * norm_walk     + 0.20 * norm_mobility
  )

# 17. load county shapefiles and merge with analysis data
options(tigris_use_cache = TRUE)

counties_sf <- counties(cb = TRUE, resolution = "20m", year = 2020) %>%
  filter(!STATEFP %in% c("02", "15", "72", "78")) %>%
  mutate(county_fips = paste0(STATEFP, COUNTYFP)) %>%
  left_join(analysis_data, by = "county_fips") %>%
  mutate(display_name = str_extract(cbsa_name, "^[^-,]+") %>% str_trim()) %>%
  left_join(rpp, by = "display_name") %>%
  st_transform(crs = 4326)

# ── color palette ─────────────────────────────────────────────────────────────
map_colors <- c("#cce5f6", "#90c4e4", "#4da6d5", "#1a7db5", "#0d4f8b", "#062a4e")

# ── ui ────────────────────────────────────────────────────────────────────────
ui <- navbarPage(
  title = "Walkability & Wellbeing Explorer",
  
  # tab 1: explore
  tabPanel("Explore",
           sidebarLayout(
             sidebarPanel(
               selectInput(
                 inputId  = "map_var",
                 label    = "Color map by:",
                 choices  = c(
                   "Walkability"    = "score_walkability",
                   "Wellbeing"      = "score_depression",
                   "Mobility"       = "score_mobility",
                   "Dining & Bars"  = "score_restaurants",
                   "Arts & Culture" = "score_culture"
                 )
               ),
               hr(),
               selectInput(
                 inputId  = "archetype_filter",
                 label    = "Highlight counties for traveler type:",
                 choices  = c(
                   "No filter"       = "none",
                   "Urban Walker"    = "score_walker",
                   "Foodie"          = "score_foodie",
                   "Culture Seeker"  = "score_culture_map",
                   "Sports Fan"      = "score_sports",
                   "Budget Traveler" = "score_budget"
                 )
               ),
               hr(),
               p("Click any county to see details.")
             ),
             mainPanel(
               leafletOutput("map", height = "600px")
             )
           )
  ),
  
  # tab 2: top metro areas
  tabPanel("Top Cities",
           sidebarLayout(
             sidebarPanel(
               selectInput(
                 inputId  = "traveler_type",
                 label    = "I am a...",
                 choices  = c(
                   "Urban Walker"    = "score_walker",
                   "Foodie"          = "score_foodie",
                   "Culture Seeker"  = "score_culture",
                   "Sports Fan"      = "score_sports",
                   "Budget Traveler" = "score_budget"
                 )
               ),
               hr(),
               selectInput(
                 inputId  = "bar_var",
                 label    = "Or rank cities by specific metric:",
                 choices  = c(
                   "Walkability Index"    = "walkability",
                   "Mobility Score"       = "mobility_score",
                   "Restaurants per 10k"  = "restaurants_per_capita",
                   "Bars per 10k"         = "bars_per_capita",
                   "Stadiums per 10k"     = "stadiums_per_capita",
                   "Cost of Living (RPP)" = "rpp"
                 )
               )
             ),
             mainPanel(
               tabsetPanel(
                 tabPanel("By Traveler Type", plotOutput("archetype_chart", height = "500px")),
                 tabPanel("By Metric",        plotOutput("barchart",        height = "500px"))
               )
             )
           )
  ),
  
  # tab 3: data story
  tabPanel("The Data Story",
           fluidRow(
             column(6, plotOutput("scatter")),
             column(6, plotOutput("boxplot"))
           )
  ),
  
  # tab 4: about
  tabPanel("About",
           fluidRow(
             column(8, offset = 2,
                    h3("About This Project"),
                    p("This app explores the relationship between walkability and mental
           wellbeing across US counties, with a focus on helping travelers
           find destinations accessible without a personal vehicle."),
                    h4("Data Sources"),
                    tags$ul(
                      tags$li("EPA National Walkability Index"),
                      tags$li("CDC PLACES: Local Data for Better Health"),
                      tags$li("US Census Bureau American Community Survey (ACS) 5-Year Estimates"),
                      tags$li("US Census Bureau County Business Patterns (CBP)"),
                      tags$li("IMLS Museum Universe Data File"),
                      tags$li("BEA Regional Price Parities by MSA")
                    ),
                    h4("How to Use This App"),
                    tags$ul(
                      tags$li("Explore tab: browse the map by variable and filter counties by traveler type. Click any county for details."),
                      tags$li("Top Cities tab: find your ideal destination by traveler archetype or specific metric."),
                      tags$li("The Data Story tab: explore the relationship between walkability and depression rates.")
                    ),
                    h4("Traveler Archetypes"),
                    tags$ul(
                      tags$li("Urban Walker — walkability (50%) + mobility score (50%)"),
                      tags$li("Foodie — restaurants per 10k (40%) + bars per 10k (30%) + walkability (30%)"),
                      tags$li("Culture Seeker — entertainment employment share (40%) + walkability (30%) + mobility score (30%)"),
                      tags$li("Sports Fan — stadiums per 10k (40%) + mobility score (30%) + walkability (30%)"),
                      tags$li("Budget Traveler — cost of living inverted (50%) + walkability (30%) + mobility score (20%)")
                    ),
                    h4("Notes & Limitations"),
                    tags$ul(
                      tags$li("All scores are normalized to 0-100 where higher is always better."),
                      tags$li("Mobility Score combines transit access rank (60%) and street grid quality rank (40%) from the EPA National Walkability Index."),
                      tags$li("Arts & Culture score uses share of local entertainment employment as a proxy for cultural amenity density."),
                      tags$li("Dining and Arts scores are capped at the 95th percentile of metro counties with population over 50k to prevent small tourist towns from skewing the scale."),
                      tags$li("Cost of living (RPP) data is available for ~400 of 869 metro areas. Cities without RPP data are excluded from Budget Traveler rankings."),
                      tags$li("Counties in Pennsylvania and Kentucky are absent due to incomplete CDC PLACES coverage.")
                    )
             )
           )
  )
)

# ── server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {
  
  # reactive palette — all variables 0-100, higher = better
  selected_pal <- reactive({
    colorNumeric(
      palette  = map_colors,  # no rev() — high values naturally dark
      domain   = counties_sf[[input$map_var]],
      na.color = "#d3d3d3"
    )
  })
  
  # reactive legend title
  selected_title <- reactive({
    switch(input$map_var,
           "score_walkability" = "Walkability (0-100)",
           "score_depression"  = "Wellbeing (0-100)",
           "score_mobility"    = "Mobility (0-100)",
           "score_restaurants" = "Dining & Bars (0-100)",
           "score_culture"     = "Arts & Culture (0-100)"
    )
  })
  
  # reactive top counties for archetype highlight
  top_counties <- reactive({
    if (input$archetype_filter == "none") return(NULL)
    counties_sf %>%
      arrange(desc(.data[[input$archetype_filter]])) %>%
      slice_head(n = 50)
  })
  
  # render map
  output$map <- renderLeaflet({
    pal <- selected_pal()
    
    m <- leaflet(counties_sf) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -96, lat = 37.8, zoom = 4) %>%
      
      addPolygons(
        fillColor   = ~pal(counties_sf[[input$map_var]]),
        fillOpacity = 0.7,
        color       = "white",
        weight      = 0.5,
        
        popup = ~paste0(
          "<b>", NAME, " County</b><br>",
          "Walkability: ",    score_walkability, " / 100<br>",
          "Mobility: ",       score_mobility,    " / 100<br>",
          "Wellbeing: ",      score_depression,  " / 100<br>",
          "Affordability: ",  ifelse(is.na(rpp), "N/A",
                                     paste0(round(100 - ((rpp - min(counties_sf$rpp, na.rm = TRUE)) /
                                                           (max(counties_sf$rpp, na.rm = TRUE) - min(counties_sf$rpp, na.rm = TRUE)) * 100)),
                                            " / 100")), "<br>",
          "Dining & Bars: ",  score_restaurants, " / 100<br>",
          "Arts & Culture: ", round(score_culture_map * 100), " / 100"
        )
      ) %>%
      
      addControl(
        html = paste0(
          "<div style='background:white; padding:10px; border-radius:5px;'>",
          "<b>", selected_title(), "</b><br>",
          "<div style='display:flex; align-items:stretch; height:150px; margin-top:5px;'>",
          "<div style='width:20px; background: linear-gradient(to bottom, #062a4e, #0d4f8b, #1a7db5, #4da6d5, #90c4e4, #cce5f6);'></div>",
          "<div style='display:flex; flex-direction:column; justify-content:space-between; margin-left:5px; font-size:11px;'>",
          "<span>100</span><span>80</span><span>60</span><span>40</span><span>20</span>",
          "</div></div></div>"
        ),
        position = "bottomright"
      )
    
    # add archetype highlight layer if filter selected
    if (!is.null(top_counties())) {
      m <- m %>%
        addPolygons(
          data        = top_counties(),
          fillColor   = "#f97316",
          fillOpacity = 0.5,
          color       = "#c2410c",
          weight      = 1.5
        ) %>%
        addLegend(
          colors   = "#f97316",
          labels   = paste("Top 50:", switch(input$archetype_filter,
                                             "score_walker"      = "Urban Walker",
                                             "score_foodie"      = "Foodie",
                                             "score_culture_map" = "Culture Seeker",
                                             "score_sports"      = "Sports Fan",
                                             "score_budget"      = "Budget Traveler"
          )),
          position = "bottomleft"
        )
    }
    m
  })
  
  # render archetype bar chart
  output$archetype_chart <- renderPlot({
    score_var <- input$traveler_type
    label <- switch(score_var,
                    "score_walker"  = "Urban Walker Score",
                    "score_foodie"  = "Foodie Score",
                    "score_culture" = "Culture Seeker Score",
                    "score_sports"  = "Sports Fan Score",
                    "score_budget"  = "Budget Traveler Score"
    )
    title <- switch(score_var,
                    "score_walker"  = "Top 15 Cities for Urban Walkers",
                    "score_foodie"  = "Top 15 Cities for Foodies",
                    "score_culture" = "Top 15 Cities for Culture Seekers",
                    "score_sports"  = "Top 15 Cities for Sports Fans",
                    "score_budget"  = "Top 15 Cities for Budget Travelers"
    )
    
    metro_data %>%
      filter(population > 100000, !is.na(.data[[score_var]])) %>%
      slice_max(order_by = .data[[score_var]], n = 15) %>%
      mutate(display_name = fct_reorder(display_name, .data[[score_var]])) %>%
      
      ggplot(aes(x = display_name, y = .data[[score_var]], fill = .data[[score_var]])) +
      geom_col() +
      geom_text(
        aes(label = round(.data[[score_var]], 2)),
        hjust = -0.2,
        size  = 3.5
      ) +
      coord_flip() +
      scale_fill_gradient(low = "#cce5f6", high = "#062a4e", guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(
        title   = title,
        x       = NULL,
        y       = label,
        caption = "Source: EPA, CDC PLACES, Census CBP, IMLS, BEA"
      ) +
      theme_minimal()
  })
  
  # render metric bar chart
  output$barchart <- renderPlot({
    metro_data %>%
      filter(population > 100000, !is.na(.data[[input$bar_var]])) %>%
      slice_max(order_by = .data[[input$bar_var]], n = 15) %>%
      mutate(display_name = fct_reorder(display_name, .data[[input$bar_var]])) %>%
      
      ggplot(aes(x = display_name, y = .data[[input$bar_var]], fill = .data[[input$bar_var]])) +
      geom_col() +
      geom_text(
        aes(label = round(.data[[input$bar_var]], 1)),
        hjust = -0.2,
        size  = 3.5
      ) +
      coord_flip() +
      scale_fill_gradient(low = "#cce5f6", high = "#062a4e", guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(
        title   = "Top 15 Metro Areas",
        x       = NULL,
        y       = selected_bar_title(),
        caption = "Source: EPA, CDC PLACES, Census CBP, IMLS, BEA"
      ) +
      theme_minimal()
  })
  
  # reactive y axis label for metric bar chart
  selected_bar_title <- reactive({
    switch(input$bar_var,
           "walkability"            = "Walkability Index",
           "mobility_score"         = "Mobility Score",
           "restaurants_per_capita" = "Restaurants per 10k Residents",
           "bars_per_capita"        = "Bars per 10k Residents",
           "stadiums_per_capita"    = "Stadiums per 10k Residents",
           "rpp"                    = "Cost of Living Index (100 = US Average)"
    )
  })
  
  # render scatter plot
  output$scatter <- renderPlot({
    ggplot(analysis_data, aes(x = walkability, y = depression_rate)) +
      geom_point(aes(size = population, color = population), alpha = 0.4) +
      geom_smooth(method = "lm", se = TRUE, color = "#062a4e", linewidth = 0.8) +
      scale_color_gradient(low = "#cce5f6", high = "#062a4e", labels = scales::label_comma()) +
      scale_size(range = c(1, 6), guide = "none") +
      labs(
        title    = "Higher Walkability Tends to Align with Lower Depression Rates",
        subtitle = "Each point represents a county; point color shows population size",
        x        = "Walkability Index",
        y        = "Depression Prevalence (%)",
        caption  = "Source: EPA Walkability Data and CDC Behavioral Risk Factor Surveillance System"
      ) +
      theme_minimal() +
      theme(plot.margin = margin(10, 10, 16, 10))
  })
  
  # render boxplot
  output$boxplot <- renderPlot({
    ggplot(analysis_data, aes(x = factor(walk_quartile), y = depression_rate)) +
      geom_boxplot(aes(fill = factor(walk_quartile))) +
      scale_fill_manual(values = c("#cce5f6", "#4da6d5", "#1a7db5", "#062a4e")) +
      labs(
        title    = "Depression Rates by Walkability Quartile",
        subtitle = "Counties are divided into quartiles based on walkability",
        x        = "Walkability Quartile",
        y        = "Depression Prevalence (%)",
        caption  = "Source: EPA Walkability Data and CDC"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
  })
}

# ── run ───────────────────────────────────────────────────────────────────────
shinyApp(ui = ui, server = server)
