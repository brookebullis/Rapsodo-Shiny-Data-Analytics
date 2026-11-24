# Rapsodo 3D Hit Projection App
# This app takes the Rapsodo hitter data and draws a projected 3D flight path for each batted ball.
# To run it, open this file in RStudio and click "Run App".

library(shiny)
library(tidyverse)
library(readxl)
library(plotly)

# read in the data
# this is the Rapsodo export. It stays in my private folder, so it is not on GitHub
file <- "../data_archive_not_for_github/Rapsodo_softball_sessions_all_players_2026-10-31.xlsx"

swings <- read_excel(file, sheet = "Hitter - Swings")
live <- read_excel(file, sheet = "Hitter - Live On Live")

# keep only the batted balls
swings <- filter(swings, `Row type` == "Shot")
live <- filter(live, `Row type` == "Shot")

# Rapsodo writes the direction like "28.2°R" or "2.1°L"
# parse_number() keeps the number, and I make it negative when the ball went left
direction_text <- c(swings$`E.Dir.`, live$`E.Dir.`)
direction <- parse_number(direction_text) * ifelse(str_detect(direction_text, "L$"), -1, 1)

# put the two sheets together in one table called hits
hits <- data.frame(
  player = str_to_lower(str_squish(c(swings$Player, live$Player))),
  date = c(as.Date(swings$`Session date`), as.Date(live$`Session date`)),
  session_type = c(swings$`Session type`, live$`Session type`),
  ev = c(as.numeric(swings$`E.Velo`), as.numeric(live$`E.Velo`)),
  la = c(as.numeric(swings$`L.Angle`), as.numeric(live$`L.Angle`)),
  direction = direction,
  dist = c(as.numeric(swings$Distance), as.numeric(live$Distance))
)

# keep the balls that have all four readings
hits <- filter(hits, !is.na(ev), !is.na(la), !is.na(direction), !is.na(dist))

# the season, and a flag for readings that look wrong
hits$year <- as.integer(format(hits$date, "%Y"))
hits$questionable <- hits$ev > 95 | hits$dist <= 5

# a group for the colors on the plots
hits$speed_group <- cut(hits$ev, breaks = c(0, 55, 65, Inf), right = FALSE,
                        labels = c("Under 55 mph", "55 to 65 mph", "65 mph or more"))

# each player gets an ID like "Player 07"
# set.seed() makes the IDs the same every time the app runs
player_names <- sort(unique(hits$player))
set.seed(190)
player_ids <- sprintf("Player %02d", sample(length(player_names)))


# the softball and the air
area <- pi * (0.097 / 2)^2    # the front of the ball, in square meters
mass <- 0.184                 # a softball, in kilograms

# the drag setting. I found it in my project draft so that the projected
# distances match Rapsodo's distances on average
drag <- 0.186

# this function flies one ball in steps of 0.01 seconds
# it uses the exit velocity (mph) and the launch angle (degrees)
# it gives back the distance out and the height (in feet) at every step
fly_one <- function(ev, la, drag) {
  speed <- ev * 0.44704       # mph to meters per second
  angle <- la * pi / 180      # degrees to radians
  vx <- speed * cos(angle)    # speed going out
  vz <- speed * sin(angle)    # speed going up
  x <- 0
  z <- 3 * 0.3048             # the ball starts 3 feet off the ground
  k <- 0.5 * 1.2 * drag * area / mass
  dt <- 0.01

  out <- x
  height <- z

  # keep going until the ball hits the ground
  while (z > 0) {
    v <- sqrt(vx^2 + vz^2)
    vx <- vx - k * v * vx * dt
    vz <- vz - (9.81 + k * v * vz) * dt
    x <- x + vx * dt
    z <- z + vz * dt
    out <- c(out, x)
    height <- c(height, max(z, 0))
  }

  data.frame(out = out / 0.3048, height = height / 0.3048)
}

# this finds where one ball lands, which is the last distance out
land <- function(ev, la, drag) {
  path <- fly_one(ev, la, drag)
  path$out[nrow(path)]
}

# this finds where every ball in a table lands
project_all <- function(d, drag) {
  landing <- numeric(nrow(d))
  for (i in 1:nrow(d)) {
    landing[i] <- land(d$ev[i], d$la[i], drag)
  }
  landing
}

# fly every ball that was hit in the air (a launch angle of 0 or more)
# balls hit on the ground are left out because the model has no bounces
hits$landing <- NA
in_air <- hits$la >= 0
hits$landing[in_air] <- project_all(hits[in_air, ], drag)

# where each ball lands on the field (side to side, and out from home plate)
hits$side <- hits$landing * sin(hits$direction * pi / 180)
hits$out <- hits$landing * cos(hits$direction * pi / 180)

# the field lines for the plots: the foul lines, the infield and an arc at 200 feet
foul_lines <- data.frame(side = c(-177, 0, 177), out = c(177, 0, 177))
infield <- data.frame(side = c(0, 42.4, 0, -42.4, 0), out = c(0, 42.4, 84.9, 42.4, 0))
angles <- seq(-pi / 4, pi / 4, length.out = 50)
arc_200 <- data.frame(side = 200 * sin(angles), out = 200 * cos(angles))


# what the app looks like
ui <- fluidPage(
  titlePanel("Rapsodo 3D Hit Projection"),

  sidebarLayout(
    sidebarPanel(
      selectInput("player", "Hitter", choices = c("All hitters" = "all")),
      checkboxInput("show_names", "Show player names", value = FALSE),
      selectInput("year", "Season", choices = c("All", sort(unique(hits$year)))),
      selectInput("session_type", "Session type", choices = c("All", sort(unique(hits$session_type)))),
      sliderInput("max_hits", "Most hits to draw", min = 10, max = 200, value = 50),
      checkboxInput("drop_bad", "Leave out questionable readings", value = TRUE)
    ),

    mainPanel(
      tabsetPanel(
        tabPanel("3D flight paths", plotlyOutput("plot_3d", height = "600px")),
        tabPanel("Spray chart", plotOutput("plot_spray", height = "600px")),
        tabPanel("Model check", plotOutput("plot_check", height = "500px")),
        tabPanel("Notes",
          br(),
          p("The flight paths are calculated, not measured. Rapsodo gives the exit velocity, launch angle and exit direction. I use gravity and air drag to work out the rest."),
          p("The drag setting was fitted so the projected distances match Rapsodo's distances on average."),
          p("Balls hit on the ground (launch angle below 0) are left out because the model has no bounces or rolling."),
          p("Questionable readings are an exit velocity above 95 mph or a distance of 5 feet or less. They are left out unless the box is unticked."),
          p("The 2026 hits come only from live on live sessions, so they should not be compared directly with the practice swings from earlier seasons."),
          p("The player names are hidden unless the box is ticked. This app reads the full Rapsodo export, so please keep it on your own computer and do not publish it online."),
          p("A projection is an estimate. It should start a conversation about a swing, and it should not be used to decide who plays.")
        )
      )
    )
  )
)


# what the app does
server <- function(input, output, session) {

  # when the "Show player names" box changes, update the hitter list
  observeEvent(input$show_names, {
    if (input$show_names) {
      labels <- str_to_title(player_names)
    } else {
      labels <- player_ids
    }
    choices <- player_names
    names(choices) <- labels
    updateSelectInput(session, "player",
                      choices = c("All hitters" = "all", choices),
                      selected = input$player)
  })

  # the hits that match the choices on the left
  filtered <- reactive({
    d <- hits[!is.na(hits$landing), ]
    if (input$player != "all") d <- d[d$player == input$player, ]
    if (input$year != "All") d <- d[d$year == input$year, ]
    if (input$session_type != "All") d <- d[d$session_type == input$session_type, ]
    if (input$drop_bad) d <- d[!d$questionable, ]
    d
  })

  # a random set of those hits, so the 3D plot does not get too crowded
  chosen <- reactive({
    d <- filtered()
    set.seed(1)
    if (nrow(d) > input$max_hits) d <- d[sample(nrow(d), input$max_hits), ]
    d
  })

  # the 3D plot
  output$plot_3d <- renderPlotly({
    d <- chosen()
    validate(need(nrow(d) > 0, "No hits match these choices."))

    colors <- c("Under 55 mph" = "steelblue", "55 to 65 mph" = "darkorange", "65 mph or more" = "firebrick")

    # start with the field, drawn flat on the ground
    fig <- plot_ly()
    fig <- add_trace(fig, data = foul_lines, x = ~side, y = ~out, z = 0, type = "scatter3d",
                     mode = "lines", line = list(color = "gray", width = 4),
                     name = "Foul lines", hoverinfo = "none")
    fig <- add_trace(fig, data = infield, x = ~side, y = ~out, z = 0, type = "scatter3d",
                     mode = "lines", line = list(color = "gray", width = 4),
                     name = "Infield", hoverinfo = "none")
    fig <- add_trace(fig, data = arc_200, x = ~side, y = ~out, z = 0, type = "scatter3d",
                     mode = "lines", line = list(color = "lightgray", width = 3),
                     name = "200 feet", hoverinfo = "none")

    # add the flight paths, one color for each exit velocity group
    for (g in levels(d$speed_group)) {
      these <- d[d$speed_group == g, ]
      if (nrow(these) == 0) next

      lines <- data.frame()
      for (i in 1:nrow(these)) {
        path <- fly_one(these$ev[i], these$la[i], drag)
        path$side <- path$out * sin(these$direction[i] * pi / 180)
        path$out <- path$out * cos(these$direction[i] * pi / 180)
        path$info <- paste0("Exit velocity: ", these$ev[i], " mph<br>",
                            "Launch angle: ", these$la[i], " degrees<br>",
                            "Projected distance: ", round(these$landing[i]), " feet")
        # the empty row at the end keeps one ball from joining to the next
        lines <- rbind(lines, path, NA)
      }

      fig <- add_trace(fig, data = lines, x = ~side, y = ~out, z = ~height, type = "scatter3d",
                       mode = "lines", line = list(color = colors[g], width = 3),
                       name = g, text = ~info, hoverinfo = "text")
    }

    layout(fig, scene = list(xaxis = list(title = "Side to side (feet)"),
                             yaxis = list(title = "Out from home plate (feet)"),
                             zaxis = list(title = "Height (feet)"),
                             aspectmode = "manual",
                             aspectratio = list(x = 1, y = 1, z = 0.4)))
  })

  # the spray chart, which is the view from above
  output$plot_spray <- renderPlot({
    d <- filtered()
    validate(need(nrow(d) > 0, "No hits match these choices."))

    ggplot(d, aes(x = side, y = out, color = speed_group)) +
      geom_path(data = foul_lines, aes(x = side, y = out), color = "gray40", inherit.aes = FALSE) +
      geom_path(data = infield, aes(x = side, y = out), color = "gray40", inherit.aes = FALSE) +
      geom_path(data = arc_200, aes(x = side, y = out), color = "gray70", inherit.aes = FALSE) +
      geom_point(size = 2, alpha = 0.7) +
      scale_color_manual(values = c("steelblue", "darkorange", "firebrick")) +
      coord_fixed() +
      labs(title = "Where the hits are projected to land",
           x = "Side to side (feet)", y = "Out from home plate (feet)",
           color = "Exit velocity") +
      theme_minimal()
  })

  # the model check: projected distance against the distance Rapsodo reported
  output$plot_check <- renderPlot({
    d <- filtered()
    d <- d[d$la >= 10 & d$la <= 60 & !d$questionable, ]
    validate(need(nrow(d) > 0, "No hits match these choices."))

    average_miss <- round(mean(abs(d$landing - d$dist)), 1)

    ggplot(d, aes(x = dist, y = landing)) +
      geom_point(alpha = 0.4) +
      geom_abline(slope = 1, intercept = 0, color = "firebrick") +
      labs(title = "Projected distance and Rapsodo distance",
           subtitle = paste("Balls hit between 10 and 60 degrees. On average the projection is off by", average_miss, "feet."),
           x = "Distance reported by Rapsodo (feet)",
           y = "Projected distance (feet)") +
      theme_minimal()
  })
}

shinyApp(ui, server)
