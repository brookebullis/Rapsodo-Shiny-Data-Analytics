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
# only the swings sheet has the spin of the batted ball, so the live hits get NA for the spin
hits <- data.frame(
  player = str_to_lower(str_squish(c(swings$Player, live$Player))),
  date = c(as.Date(swings$`Session date`), as.Date(live$`Session date`)),
  session_type = c(swings$`Session type`, live$`Session type`),
  ev = c(as.numeric(swings$`E.Velo`), as.numeric(live$`E.Velo`)),
  la = c(as.numeric(swings$`L.Angle`), as.numeric(live$`L.Angle`)),
  direction = direction,
  dist = c(as.numeric(swings$Distance), as.numeric(live$Distance)),
  spin = c(as.numeric(swings$Spin), rep(NA, nrow(live))),
  spin_dir = c(swings$`Spin Dir.`, rep(NA, nrow(live)))
)

# keep the balls that have all four readings
hits <- filter(hits, !is.na(ev), !is.na(la), !is.na(direction), !is.na(dist))

# the season, and a flag for readings that look wrong
hits$year <- as.integer(format(hits$date, "%Y"))
hits$questionable <- hits$ev > 95 | hits$dist <= 5

# Spin Dir. is a clock time like "12:10", where 12:00 is pure backspin and 6:00 is pure topspin
# this turns it into degrees, so 12:00 is 0 degrees and 3:00 is 90 degrees
clock_parts <- str_split_fixed(hits$spin_dir, ":", 2)
hits$clock <- (as.numeric(clock_parts[, 1]) %% 12 + as.numeric(clock_parts[, 2]) / 60) * 30

# I put every session type under one group called Live
# this includes Pitching Machine, Batting Practice and Soft Toss/Front Flips, so all of the hits are still used
# the original session type is still saved in hits$session_type
hits$session_group <- "Live"

# the first and last session dates, for the date boxes in the app
first_date <- min(hits$date, na.rm = TRUE)
last_date <- max(hits$date, na.rm = TRUE)

# each player gets an ID like "Player 07"
# set.seed() makes the IDs the same every time the app runs
player_names <- sort(unique(hits$player))
set.seed(190)
player_ids <- sprintf("Player %02d", sample(length(player_names)))

# how many seasons of data each hitter has, and their first and last season
first_year <- tapply(hits$year, hits$player, min)
last_year <- tapply(hits$year, hits$player, max)
number_of_seasons <- tapply(hits$year, hits$player, function(x) length(unique(x)))

# this builds the list of hitters for the drop down menu
# the hitters are grouped by how many seasons of data they have
make_choices <- function(show_names) {
  if (show_names) {
    labels <- str_to_title(player_names)
  } else {
    labels <- player_ids
  }
  years <- ifelse(first_year[player_names] == last_year[player_names],
                  as.character(first_year[player_names]),
                  paste(first_year[player_names], "to", last_year[player_names]))
  labels <- paste0(labels, " (", years, ")")

  choices <- list("All hitters" = "all")
  for (n in sort(unique(number_of_seasons), decreasing = TRUE)) {
    these <- number_of_seasons[player_names] == n
    group <- player_names[these]
    names(group) <- labels[these]
    group <- group[order(names(group))]
    heading <- paste(n, ifelse(n == 1, "season", "seasons"), "of data")
    choices[[heading]] <- group
  }
  choices
}


# the SCIAC softball fields, in feet from home plate
# left_line is down the left field line, center is to straight away center field, and right_line is down the right field line
# Chapman, Claremont-Mudd-Scripps and Redlands put their numbers on their athletics websites
# the other schools do not, so I measured those from satellite images on Google Maps
# the measured numbers are estimates that can be off by about 5 to 10 feet (more at Cal Lutheran), so change them here if you know the real numbers
sciac_fields <- data.frame(
  school = c("Pomona-Pitzer", "Cal Lutheran", "Chapman", "Claremont-Mudd-Scripps",
             "La Verne", "Occidental", "Redlands", "Whittier"),
  field_name = c("Wig Beach Field", "Hutton Field", "El Camino Real Park", "Athena Field",
                 "Campus West softball field", "Bell Field", "Field of Dreams", "Palmer Softball Field"),
  left_line = c(190, 215, 209, 210, 195, 195, 190, 195),
  center = c(210, 230, 230, 235, 215, 205, 220, 200),
  right_line = c(190, 225, 210, 210, 195, 195, 190, 195),
  source = c("Estimated from Google Maps and checked twice (the athletics website gives no numbers)",
             "Estimated from satellite images (the athletics website gives no numbers)",
             "Listed on the Chapman athletics website",
             "Listed on the Claremont-Mudd-Scripps athletics website",
             "Estimated from satellite images (the athletics website gives no numbers)",
             "Estimated from satellite images (the athletics website gives no numbers)",
             "Listed on the Redlands athletics website",
             "Estimated from satellite images (the athletics website gives no numbers)"),
  note = c("Two separate Google Maps checks gave about 206 to 207 feet to center and about 187 to 197 feet down the lines. The app has always used 210 and 190.",
           "The infield is being rebuilt in the satellite image, so home plate could not be seen and these are the least certain numbers.",
           "The website lists left field 209, center field 230 and right field 210.",
           "The website lists 210, 235 and 210 for Athena Field.",
           "This is the Campus West field beside the La Verne baseball field. Home plate and the chalk lines were easy to see.",
           "Home plate and the chalk lines were easy to see. The fence is a little farther away at center field than at the foul poles.",
           "The website says 190 feet down the lines and more than 220 feet to center, so 220 is used.",
           "Home plate was found from the pitching circle. The left and right lines came out about the same."),
  stringsAsFactors = FALSE
)

# this gives the points of a circle
make_circle <- function(x, y, r) {
  a <- seq(0, 2 * pi, length.out = 100)
  data.frame(side = x + r * cos(a), out = y + r * sin(a))
}

# make_field() builds everything about the outfield for one field, from the three distances
# the fence is part of a circle that passes through the left foul pole, the center field point and the right foul pole
# this works out where the middle of that circle is and how big it is, and then makes the shapes that the plots draw
make_field <- function(left_line, center, right_line) {
  # the foul poles are 45 degrees to the left and right of the center line, so each one is as far over as it is out
  pole_left <- left_line / sqrt(2)
  pole_right <- right_line / sqrt(2)

  # the middle of the circle (circle_x and circle_y) is the same distance from all three points
  # setting the distances from the left pole and the center point equal, and then the center point and the right pole equal,
  # gives two straight line equations. solve() works out the answer
  equations <- matrix(c(2 * pole_left, 2 * (center - pole_left),
                        2 * pole_right, 2 * (pole_right - center)),
                      nrow = 2, byrow = TRUE)
  answers <- c(center^2 - 2 * pole_left^2, 2 * pole_right^2 - center^2)
  middle <- solve(equations, answers)
  circle_x <- middle[1]
  circle_y <- middle[2]
  circle_r <- sqrt(circle_x^2 + (center - circle_y)^2)

  # the fence, drawn as an arc from the left foul pole to the right foul pole
  angle_left <- atan2(pole_left - circle_y, -pole_left - circle_x)
  angle_right <- atan2(pole_right - circle_y, pole_right - circle_x)
  fence_angles <- seq(angle_left, angle_right, length.out = 60)
  fence <- data.frame(side = circle_x + circle_r * cos(fence_angles),
                      out = circle_y + circle_r * sin(fence_angles))

  # the warning track is the strip of dirt along the fence (about 12 feet wide)
  track_inner <- data.frame(side = circle_x + (circle_r - 12) * cos(fence_angles),
                            out = circle_y + (circle_r - 12) * sin(fence_angles))

  # the grass: home plate, then along the fence
  grass <- rbind(data.frame(side = 0, out = 0), fence)

  # the foul lines go from the left foul pole to home plate and then to the right foul pole
  foul_lines <- data.frame(side = c(-pole_left, 0, pole_right), out = c(pole_left, 0, pole_right))

  # this finds how far the fence is from home plate in any direction between the foul lines
  # (the direction is in degrees, with negative numbers to the left of center)
  fence_at <- function(direction) {
    a <- direction * pi / 180
    toward_middle <- circle_x * sin(a) + circle_y * cos(a)
    distance <- toward_middle + sqrt(toward_middle^2 - circle_x^2 - circle_y^2 + circle_r^2)
    ifelse(abs(direction) <= 45, distance, NA)
  }

  # the labels for the fence distances, just past the fence
  fence_labels <- data.frame(side = c(-pole_left - 6, 0, pole_right + 6),
                             out = c(pole_left + 10, center + 8, pole_right + 10),
                             label = paste(c(left_line, center, right_line), "ft"))

  # the names of the parts of the outfield, a little farther back than the fence
  name_angles <- c(-27, 0, 27)
  name_distance <- fence_at(name_angles) + 24
  field_names <- data.frame(side = name_distance * sin(name_angles * pi / 180),
                            out = name_distance * cos(name_angles * pi / 180),
                            label = c("Left field", "Center field", "Right field"))

  list(left_line = left_line, center = center, right_line = right_line,
       pole_left = pole_left, pole_right = pole_right,
       fence = fence, track_inner = track_inner, grass = grass, foul_lines = foul_lines,
       fence_at = fence_at, fence_labels = fence_labels, field_names = field_names)
}

# the parts of the field that are the same on every field
# the infield dirt is a circle with a 60 foot radius, and the middle is 43 feet from home plate
# the pitching circle has an 8 foot radius
infield_dirt <- make_circle(0, 43, 60)
pitching_circle <- make_circle(0, 43, 8)

# the base paths (the bases are 60 feet apart)
base_path <- data.frame(side = c(0, 42.4, 0, -42.4, 0), out = c(0, 42.4, 84.9, 42.4, 0))
bases <- data.frame(side = c(42.4, 0, -42.4), out = c(42.4, 84.9, 42.4))

# home plate is drawn bigger than the real size so it can be seen
home_plate <- data.frame(side = c(-2, 2, 2, 0, -2), out = c(0, 0, 2, 4, 2))


# these are for showing the field distances clearly on the plots
# side_labels() writes a side to side distance with L for left field and R for right field
side_labels <- function(x) {
  ifelse(x < 0, paste(abs(x), "L"), ifelse(x > 0, paste(x, "R"), "0"))
}

# the distance rings are the same distance from home plate all the way around
ring_distances <- c(100, 150)

# make_ring() gives the points of one ring, but only where the ring is inside the fence
# fence_at is the function for the chosen field that says how far the fence is in each direction
make_ring <- function(distance, fence_at) {
  degrees <- seq(-45, 45, length.out = 91)
  ring <- data.frame(side = distance * sin(degrees * pi / 180),
                     out = distance * cos(degrees * pi / 180))
  ring[distance <= fence_at(degrees) - 1, ]
}

# the labels for the rings, just outside the left field foul line (49 degrees to the left of center), where the paths do not cover them
ring_labels <- data.frame(side = -ring_distances * sin(49 * pi / 180),
                          out = ring_distances * cos(49 * pi / 180),
                          label = paste(ring_distances, "ft"))

# the labels for the four base paths (the bases are 60 feet apart), a little outside each path
base_labels <- data.frame(side = c(28.2, 28.2, -28.2, -28.2),
                          out = c(14.2, 70.6, 70.6, 14.2),
                          label = "60 ft")


# the softball and the air
area <- pi * (0.097 / 2)^2    # the front of the ball, in square meters
ball_radius <- 0.097 / 2      # half the width of the ball, in meters
mass <- 0.184                 # a softball, in kilograms

# the drag setting. I found it in my project draft so that the projected
# distances match Rapsodo's distances on average
drag <- 0.186

# the settings for the model that includes spin
# I tried many drag and lift settings together on the 1,043 hits that have spin readings and launch angles from 10 to 60 degrees
# these two gave the smallest average miss compared with Rapsodo's distances
drag_with_spin <- 0.295
lift_setting <- 0.33

# how thick the air is, in kilograms per cubic meter
# the drag setting was fitted with an air density of 1.2, which is about 68 F at sea level
air_density <- 1.2

# this function flies a whole table of balls at the same time, in steps of 0.01 seconds
# the table needs the exit velocity (ev, mph), launch angle (la, degrees), direction (degrees),
# spin (rpm) and clock (degrees) of each ball
# density is how thick the air is
# drag and lift_setting can be one number or a number for each ball (a lift_setting of 0 means no spin)
# fence_at is the function for the chosen field that says how far the fence is in each direction
# it gives back where each ball lands (in feet) and how high it is when it gets to the fence
# if keep_path is TRUE it also gives back the side, out and height of every ball at every step
fly_balls <- function(d, density, drag, lift_setting, fence_at, keep_path = FALSE) {
  n <- nrow(d)
  speed <- d$ev * 0.44704     # mph to meters per second
  angle <- d$la * pi / 180    # degrees to radians
  turn <- d$direction * pi / 180

  # where each ball is (side to side, out from home plate, and up), in meters
  # the ball starts 3 feet off the ground
  px <- rep(0, n)
  py <- rep(0, n)
  pz <- rep(3 * 0.3048, n)

  # how fast each ball is going in those three directions
  vx <- speed * cos(angle) * sin(turn)
  vy <- speed * cos(angle) * cos(turn)
  vz <- speed * sin(angle)

  # the drag and the lift settings for each ball
  k <- 0.5 * density * rep_len(drag, n) * area / mass
  lift_k <- 0.5 * density * area * rep_len(lift_setting, n) * ball_radius / mass

  # the backspin of each ball in radians per second (topspin is negative)
  # a ball with no spin reading gets 0, so it has no lift
  # the spin is turned to point across the direction the ball is going
  backspin <- d$spin * 2 * pi / 60 * cos(d$clock * pi / 180)
  backspin[is.na(backspin)] <- 0
  spin_x <- backspin * cos(turn)
  spin_y <- -backspin * sin(turn)

  dt <- 0.01
  max_steps <- 1500
  flying <- rep(TRUE, n)
  reached_fence <- rep(FALSE, n)
  height_at_fence <- rep(NA_real_, n)

  # these hold the path of every ball when keep_path is TRUE (the first column is the start)
  if (keep_path) {
    path_side <- matrix(NA_real_, n, max_steps + 1)
    path_out <- path_side
    path_height <- path_side
    path_side[, 1] <- px
    path_out[, 1] <- py
    path_height[, 1] <- pz
  }

  step <- 0
  while (any(flying) && step < max_steps) {
    step <- step + 1
    i <- which(flying)

    # the speed of the ball
    rx <- vx[i]
    ry <- vy[i]
    rz <- vz[i]
    v <- sqrt(rx^2 + ry^2 + rz^2)

    # drag slows the ball down, gravity pulls it down, and lift comes from the spin
    ax <- -k[i] * v * rx + lift_k[i] * spin_y[i] * rz
    ay <- -k[i] * v * ry - lift_k[i] * spin_x[i] * rz
    az <- -9.81 - k[i] * v * rz + lift_k[i] * (spin_x[i] * ry - spin_y[i] * rx)

    vx[i] <- vx[i] + ax * dt
    vy[i] <- vy[i] + ay * dt
    vz[i] <- vz[i] + az * dt
    px[i] <- px[i] + vx[i] * dt
    py[i] <- py[i] + vy[i] * dt
    pz[i] <- pz[i] + vz[i] * dt

    # has the ball just gotten to the fence? if so, save how high it is (in feet)
    feet_out <- sqrt(px[i]^2 + py[i]^2) / 0.3048
    degrees <- atan2(px[i], py[i]) * 180 / pi
    reached <- !reached_fence[i] & feet_out >= fence_at(degrees)
    reached[is.na(reached)] <- FALSE
    height_at_fence[i[reached]] <- pz[i[reached]] / 0.3048
    reached_fence[i[reached]] <- TRUE

    if (keep_path) {
      path_side[i, step + 1] <- px[i]
      path_out[i, step + 1] <- py[i]
      path_height[i, step + 1] <- pmax(pz[i], 0)
    }

    # a ball that is on the ground stops flying
    flying[i[pz[i] <= 0]] <- FALSE
  }

  landings <- data.frame(side = px / 0.3048, out = py / 0.3048,
                         landing = sqrt(px^2 + py^2) / 0.3048,
                         height_at_fence = height_at_fence)

  if (keep_path) {
    keep <- 1:(step + 1)
    return(list(landings = landings,
                side = path_side[, keep, drop = FALSE] / 0.3048,
                out = path_out[, keep, drop = FALSE] / 0.3048,
                height = path_height[, keep, drop = FALSE] / 0.3048))
  }
  landings
}

# this says what happens to each ball when it gets to the fence
# a ball that gets to the fence higher than the fence is over the fence
# a ball that gets there lower than that hits the fence
fence_result <- function(d, fence_height) {
  result <- ifelse(is.na(d$height_at_fence), "In the field",
                   ifelse(d$height_at_fence > fence_height, "Over the fence", "Hits the fence"))
  angle <- atan2(d$land_side, d$land_out) * 180 / pi
  result[is.na(d$height_at_fence) & abs(angle) > 45] <- "Foul ball"
  result
}

# the balls that were hit in the air (a launch angle of 0 or more)
# balls hit on the ground are left out because the model has no bounces
in_air_hits <- hits[hits$la >= 0, ]


# the zones for the player report
# the direction of a ball is in degrees from the center line, with negative numbers to the left of center
# the foul lines are at -45 and 45 degrees
# change these three numbers to make the zones bigger or smaller
line_cut <- 35       # a ball between 35 and 45 degrees from center is down a foul line
center_cut <- 12     # a ball less than 12 degrees from center is hit to center field
infield_cut <- 100   # a ball that lands closer than 100 feet from home plate is an infield ball

# the five directions, from the left field line to the right field line
# the strips down the foul lines are narrow, so a hitter who hits it down the line a lot stands out
direction_edges <- c(-45, -line_cut, -center_cut, center_cut, line_cut, 45)
direction_names <- c("Left field line", "Left field", "Center field", "Right field", "Right field line")
depth_names <- c("Infield", "Outfield")

# every zone is a direction and a depth, like "Left field line, infield", and foul balls are the last one
zone_names <- c(paste(rep(direction_names, each = 2), tolower(depth_names), sep = ", "), "Foul ball")

# count_zones() puts each ball in a zone and counts the balls in every zone
# it needs the landing spot of each ball (land_side, land_out and landing), so use it on the projected hits
# it gives back one row for every zone, even a zone with no balls
count_zones <- function(d) {
  # the direction of each landing spot, in degrees from the center line
  angle <- atan2(d$land_side, d$land_out) * 180 / pi
  direction_zone <- as.character(cut(angle, breaks = direction_edges, labels = direction_names, include.lowest = TRUE))
  depth_zone <- ifelse(d$landing < infield_cut, "infield", "outfield")

  # cut() gives NA for a ball outside the foul lines, and that ball is a foul ball
  zone <- ifelse(is.na(direction_zone), "Foul ball", paste(direction_zone, depth_zone, sep = ", "))
  balls <- as.integer(table(factor(zone, levels = zone_names)))

  data.frame(zone = zone_names,
             direction = c(rep(direction_names, each = 2), "Foul ball"),
             depth = c(rep(depth_names, 5), "Foul ball"),
             balls = balls,
             percent = if (sum(balls) > 0) 100 * balls / sum(balls) else rep(0, length(balls)),
             stringsAsFactors = FALSE)
}

# zone_chart() draws the field with every zone colored by the share of balls that landed in it
# zones is the table from count_zones(), f is the chosen field, and top is the biggest share, so two charts can use the same colors
zone_chart <- function(zones, f, title, subtitle, top) {
  shapes <- data.frame()
  labels <- data.frame()
  middles <- (direction_edges[1:5] + direction_edges[2:6]) / 2

  for (i in 1:5) {
    angles <- seq(direction_edges[i], direction_edges[i + 1], length.out = 15)
    for (depth in depth_names) {
      # the infield zone is a slice from home plate out to infield_cut, and the outfield zone goes from there to the fence
      if (depth == "Infield") {
        inner <- rep(0, 15)
        outer <- rep(infield_cut, 15)
        label_distance <- infield_cut * 0.7
      } else {
        inner <- rep(infield_cut, 15)
        outer <- f$fence_at(angles)
        label_distance <- (infield_cut + f$fence_at(middles[i])) / 2
      }
      zone_name <- paste(direction_names[i], tolower(depth), sep = ", ")
      row <- zones[zones$zone == zone_name, ]

      # the points go out along the outer edge and then back along the inner edge
      shapes <- rbind(shapes, data.frame(
        zone = zone_name, percent = row$percent,
        side = c(outer * sin(angles * pi / 180), rev(inner) * sin(rev(angles) * pi / 180)),
        out = c(outer * cos(angles * pi / 180), rev(inner) * cos(rev(angles) * pi / 180))))

      # the percent is written in the zone, but a zone with no balls is left blank
      if (row$balls > 0) {
        percent_text <- ifelse(round(row$percent) == 0, "<1%", paste0(round(row$percent), "%"))
        labels <- rbind(labels, data.frame(side = label_distance * sin(middles[i] * pi / 180),
                                           out = label_distance * cos(middles[i] * pi / 180),
                                           label = percent_text))
      }
    }
  }

  # the names of the five directions, just past the fence
  name_distance <- f$fence_at(middles) + 20
  direction_labels <- data.frame(side = name_distance * sin(middles * pi / 180),
                                 out = name_distance * cos(middles * pi / 180),
                                 label = c("Left line", "Left field", "Center field", "Right field", "Right line"))
  x_max <- max(f$pole_left, f$pole_right) + 35

  ggplot() +
    geom_polygon(data = shapes, aes(x = side, y = out, group = zone, fill = percent), color = "white", linewidth = 0.7) +
    geom_path(data = f$fence, aes(x = side, y = out), color = "#2f4a3a", linewidth = 1.5) +
    geom_path(data = f$foul_lines, aes(x = side, y = out), color = "white", linewidth = 1) +
    geom_path(data = base_path, aes(x = side, y = out), color = "gray40", linewidth = 0.6) +
    geom_point(data = bases, aes(x = side, y = out), shape = 22, fill = "white", color = "gray40", size = 3) +
    geom_polygon(data = home_plate, aes(x = side, y = out), fill = "white", color = "gray40") +
    geom_text(data = labels, aes(x = side, y = out, label = label), size = 3.8, fontface = "bold", color = "#14231a") +
    geom_text(data = direction_labels, aes(x = side, y = out, label = label), size = 3.4, color = "#14231a") +
    scale_fill_gradient(low = "white", high = "#d94801", limits = c(0, top), name = "Share of balls (%)") +
    coord_fixed(xlim = c(-x_max, x_max), ylim = c(-15, f$center + 40), expand = FALSE) +
    labs(title = title, subtitle = subtitle, x = NULL, y = NULL) +
    theme_minimal() +
    theme(panel.background = element_rect(fill = "#eef2ea", color = NA),
          panel.grid = element_blank(), axis.text = element_blank(),
          legend.position = "bottom", legend.key.width = unit(1.5, "cm"))
}

# period_stats() gives the numbers for the summary table of one period, as text
period_stats <- function(d) {
  if (nrow(d) == 0) return(rep("no balls", 7))
  as.character(c(nrow(d),
                 round(mean(d$ev), 1),
                 round(mean(d$la), 1),
                 round(mean(d$landing)),
                 round(max(d$landing)),
                 sum(d$result == "Over the fence"),
                 sum(d$result == "Hits the fence")))
}

# describe_zones() writes a few sentences about one period, from the table that count_zones() gives
describe_zones <- function(zones, label) {
  total <- sum(zones$balls)
  if (total == 0) return(paste0(label, ": no balls match these choices."))

  text <- paste0(label, ": ", total, " balls.")
  fair <- zones[zones$zone != "Foul ball", ]
  if (sum(fair$balls) > 0) {
    top <- fair[which.max(fair$balls), ]
    text <- paste0(text, " The most common zone was ", top$zone, " (", round(top$percent), "%).")
  }
  down_the_lines <- sum(zones$percent[zones$direction %in% c("Left field line", "Right field line")])
  infield <- sum(zones$percent[zones$depth == "Infield"])
  foul <- zones$percent[zones$zone == "Foul ball"]
  paste0(text, " Down the foul lines: ", round(down_the_lines), "%. Infield: ", round(infield),
         "%. Foul balls: ", round(foul), "%.")
}

# the dates of a period, written out for the chart titles
period_text <- function(dates) {
  paste(format(dates[1], "%b %d, %Y"), "to", format(dates[2], "%b %d, %Y"))
}


# the colors for the exit velocity, from slow (blue) to fast (red)
ev_colors <- c("#2b83ba", "#fdae61", "#d7191c")
ev_scale <- list(list(0, ev_colors[1]), list(0.5, ev_colors[2]), list(1, ev_colors[3]))   # the same colors in the form plotly wants
ev_low <- 40
ev_high <- 85


# these two functions draw flat shapes on the ground in the 3D plot
# add_fan() fills in a shape when the first row is the middle point and the other rows go around the edge
add_fan <- function(fig, shape, height, color) {
  n <- nrow(shape)
  add_trace(fig, type = "mesh3d", x = shape$side, y = shape$out, z = rep(height, n),
            i = rep(0, n - 2), j = 1:(n - 2), k = 2:(n - 1),
            intensity = rep(0, n), cmin = 0, cmax = 1, colorscale = list(c(0, 1), c(color, color)),
            showscale = FALSE, opacity = 1, flatshading = TRUE,
            lighting = list(ambient = 1, diffuse = 0, specular = 0),
            hoverinfo = "none", showlegend = FALSE)
}

# add_strip() fills in the space between two lines of points (used for the warning track and the fence)
add_strip <- function(fig, line_one, height_one, line_two, height_two, color) {
  n <- nrow(line_one)
  first <- 0:(n - 2)
  add_trace(fig, type = "mesh3d",
            x = c(line_one$side, line_two$side), y = c(line_one$out, line_two$out),
            z = c(rep(height_one, n), rep(height_two, n)),
            i = c(first, first + 1), j = c(first + 1, first + n + 1), k = c(first + n, first + n),
            intensity = rep(0, 2 * n), cmin = 0, cmax = 1, colorscale = list(c(0, 1), c(color, color)),
            showscale = FALSE, opacity = 1, flatshading = TRUE,
            lighting = list(ambient = 1, diffuse = 0, specular = 0),
            hoverinfo = "none", showlegend = FALSE)
}


# what the app looks like
ui <- fluidPage(
  titlePanel("Rapsodo 3D Hit Projection"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("player", "Hitter", choices = make_choices(FALSE)),
      helpText("The hitters are grouped by how many seasons of data they have."),
      checkboxInput("show_names", "Show player names", value = FALSE),
      selectInput("year", "Season", choices = c("All", sort(unique(hits$year)))),
      dateRangeInput("dates", "Start date and end date",
                     start = first_date, end = last_date, min = first_date, max = last_date),
      actionButton("reset_dates", "Use all dates"),
      br(), br(),
      selectInput("session_group", "Session type", choices = sort(unique(hits$session_group))),
      sliderInput("max_hits", "Most flight paths to draw", min = 10, max = 200, value = 50),
      helpText("Only the 3D tab uses this. The other tabs use every hit."),
      checkboxInput("drop_bad", "Leave out questionable readings", value = TRUE),

      tags$hr(),
      h4("Field"),
      selectInput("field", "SCIAC softball field",
                  choices = setNames(sciac_fields$school,
                                     paste0(sciac_fields$school, " (", sciac_fields$field_name, ")")),
                  selected = "Pomona-Pitzer"),
      uiOutput("field_note"),

      tags$hr(),
      h4("3D view"),
      selectInput("view", "Camera position",
                  choices = c("Behind home plate" = "behind",
                              "From above (best for side to side feet)" = "above",
                              "From the side (best for height)" = "side")),

      tags$hr(),
      numericInput("fence_height", "Fence height (feet)", value = 5, min = 1, max = 20),
      helpText("This is a guess. Change it to the real height of the fence.")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("3D flight paths", plotlyOutput("plot_3d", height = "760px")),
        tabPanel("Spray chart", plotOutput("plot_spray", height = "760px")),
        tabPanel("Player report",
          br(),
          fluidRow(
            column(4,
                   selectInput("report_player", "Hitter", choices = make_choices(FALSE)),
                   checkboxInput("report_compare", "Compare with a second period", value = FALSE)),
            column(4,
                   dateRangeInput("report_dates_a", "Period A: start date and end date",
                                  start = first_date, end = last_date, min = first_date, max = last_date)),
            column(4,
                   conditionalPanel("input.report_compare",
                     dateRangeInput("report_dates_b", "Period B: start date and end date",
                                    start = as.Date(paste0(max(hits$year), "-01-01")), end = last_date,
                                    min = first_date, max = last_date)))
          ),
          uiOutput("report_heading"),
          uiOutput("report_charts"),
          uiOutput("report_words"),
          h4("How the field is split"),
          p(paste0("The field is split into five directions and two depths. The strips down the foul lines are the ",
                   45 - line_cut, " degrees next to each line. Center field is the ", 2 * center_cut,
                   " degrees around the center line, and left field and right field are in between. A ball that lands closer than ",
                   infield_cut, " feet from home plate is an infield ball, and a ball that lands farther out is an outfield ball. ",
                   "Foul balls are counted too, so the percents add up to 100. The export does not say which side a hitter bats from, ",
                   "so the zones say left field and right field.")),
          h4("Summary"),
          tableOutput("report_stats"),
          h4("Every zone"),
          tableOutput("report_zone_table")
        )
      )
    )
  )
)


# what the app does
server <- function(input, output, session) {

  # when the "Show player names" box changes, update the hitter list
  observeEvent(input$show_names, {
    updateSelectInput(session, "player",
                      choices = make_choices(input$show_names),
                      selected = input$player)
    updateSelectInput(session, "report_player",
                      choices = make_choices(input$show_names),
                      selected = input$report_player)
  })

  # the "Use all dates" button puts the first and last dates back
  observeEvent(input$reset_dates, {
    updateDateRangeInput(session, "dates", start = first_date, end = last_date)
  })

  # the field that is chosen in the Field box, with its fence and everything else drawn from it
  field <- reactive({
    row <- sciac_fields[sciac_fields$school == input$field, ]
    f <- make_field(row$left_line, row$center, row$right_line)
    f$name <- paste0(row$school, " (", row$field_name, ")")
    f
  })

  # the three distances under the Field box
  output$field_note <- renderUI({
    f <- field()
    HTML(paste0("Home to left foul pole: ", f$left_line, " ft<br>",
                "Home to center field: ", f$center, " ft<br>",
                "Home to right foul pole: ", f$right_line, " ft"))
  })

  # fly every ball that was hit in the air
  # this only runs again when the field changes
  projection <- reactive({
    f <- field()
    d <- in_air_hits

    landings <- fly_balls(d, air_density, drag, 0, f$fence_at)

    d$drag_used <- drag
    d$lift_used <- 0
    d$landing <- landings$landing
    d$land_side <- landings$side
    d$land_out <- landings$out
    d$height_at_fence <- landings$height_at_fence
    d
  })

  # the hits that match the choices on the left
  filtered <- reactive({
    req(input$fence_height)
    d <- projection()
    if (input$player != "all") d <- d[d$player == input$player, ]
    if (input$year != "All") d <- d[d$year == input$year, ]

    # keep the hits from sessions between the start date and the end date
    # a date box that was cleared (NA) is skipped
    if (!is.na(input$dates[1])) d <- d[d$date >= input$dates[1], ]
    if (!is.na(input$dates[2])) d <- d[d$date <= input$dates[2], ]

    if (input$session_group != "All") d <- d[d$session_group == input$session_group, ]
    if (input$drop_bad) d <- d[!d$questionable, ]

    # what happens to each ball at the fence
    d$result <- fence_result(d, input$fence_height)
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
    f <- field()
    d <- chosen()
    validate(need(nrow(d) > 0, "No hits match these choices."))

    # fly the chosen balls again, this time keeping the whole path of each one
    flight <- fly_balls(d, air_density, d$drag_used, d$lift_used, f$fence_at, keep_path = TRUE)

    paths <- data.frame()
    for (i in 1:nrow(d)) {
      in_flight <- !is.na(flight$height[i, ])
      path <- data.frame(side = flight$side[i, in_flight],
                         out = flight$out[i, in_flight],
                         height = flight$height[i, in_flight])
      path$ev <- d$ev[i]
      path$info <- paste0("Exit velocity: ", d$ev[i], " mph<br>",
                          "Launch angle: ", d$la[i], " degrees<br>",
                          "Projected distance: ", round(d$landing[i]), " feet<br>",
                          d$result[i])
      # the empty row at the end keeps one ball from joining to the next
      paths <- rbind(paths, path, NA)
    }

    # the size of the 3D box, so it fits the field and the farthest ball
    x_max <- max(170, ceiling(max(abs(d$land_side)) / 10) * 10 + 10)
    y_max <- max(250, ceiling((f$center + 40) / 10) * 10, ceiling(max(d$land_out) / 10) * 10 + 10)
    z_max <- max(60, input$fence_height + 5, ceiling(max(paths$height, na.rm = TRUE) / 10) * 10)

    # the tick marks on the three axes, every 50 feet for side to side and out, and every 20 feet for height
    x_ticks <- seq(-300, 300, 50)
    x_ticks <- x_ticks[abs(x_ticks) <= x_max]
    y_ticks <- seq(0, 300, 50)
    y_ticks <- y_ticks[y_ticks <= y_max]
    z_ticks <- seq(0, z_max, 20)

    # thin white lines on the ground every 50 feet side to side, like graph paper, so the side to side feet are easy to read
    grid_lines <- data.frame(side = c(rbind(x_ticks, x_ticks, NA)),
                             out = rep(c(-30, y_max, NA), length(x_ticks)))

    # the ground: foul territory grass, then the fair grass, the warning track, the infield dirt and the pitching circle
    ground <- data.frame(side = c(-x_max, x_max, x_max, -x_max), out = c(-30, -30, y_max, y_max))
    fig <- plot_ly()
    fig <- add_fan(fig, ground, 0, "#b5cfa4")
    fig <- add_fan(fig, f$grass, 0.2, "#5f9f4d")
    fig <- add_strip(fig, f$fence, 0.4, f$track_inner, 0.4, "#b98557")
    fig <- add_fan(fig, infield_dirt, 0.4, "#c8885a")
    fig <- add_fan(fig, pitching_circle, 0.6, "#d69b6c")

    # the fence is a wall, and it is as tall as the fence height box says
    fig <- add_strip(fig, f$fence, 0, f$fence, input$fence_height, "#2f4a3a")

    # the white lines and the bases
    fig <- add_trace(fig, x = f$foul_lines$side, y = f$foul_lines$out, z = 0.8, type = "scatter3d",
                     mode = "lines", line = list(color = "white", width = 5),
                     hoverinfo = "none", showlegend = FALSE)
    fig <- add_trace(fig, x = base_path$side, y = base_path$out, z = 0.8, type = "scatter3d",
                     mode = "lines", line = list(color = "white", width = 3),
                     hoverinfo = "none", showlegend = FALSE)
    fig <- add_trace(fig, x = c(bases$side, 0), y = c(bases$out, 0), z = 1,
                     type = "scatter3d", mode = "markers",
                     marker = list(color = "white", size = 5, symbol = "square",
                                   line = list(color = "gray40", width = 1)),
                     hoverinfo = "none", showlegend = FALSE)

    # the graph paper lines, and a dashed ring at 100 and 150 feet from home plate
    # (from the side the graph paper lines would just look like stripes, so they are left off in that view)
    if (input$view != "side") {
      fig <- add_trace(fig, x = grid_lines$side, y = grid_lines$out, z = 0.7, type = "scatter3d",
                       mode = "lines", line = list(color = "rgba(255, 255, 255, 0.45)", width = 2),
                       hoverinfo = "none", showlegend = FALSE)
    }
    for (r in ring_distances) {
      ring <- make_ring(r, f$fence_at)
      fig <- add_trace(fig, x = ring$side, y = ring$out, z = 0.75, type = "scatter3d",
                       mode = "lines", line = list(color = "white", width = 3, dash = "dash"),
                       hoverinfo = "none", showlegend = FALSE)
    }

    # the distance labels in dark writing: the rings, the fence, the base paths and the parts of the outfield
    # from the side they would pile up on top of each other, so they are left off in that view
    if (input$view != "side") {
      labels <- rbind(ring_labels, f$fence_labels, base_labels, f$field_names)
      fig <- add_trace(fig, x = labels$side, y = labels$out, z = 1.2, type = "scatter3d", mode = "text",
                       text = labels$label, textfont = list(color = "#14231a", size = 13),
                       hoverinfo = "none", showlegend = FALSE)
    }

    # the flat shadow of each flight path on the ground
    fig <- add_trace(fig, x = paths$side, y = paths$out, z = 1, type = "scatter3d",
                     mode = "lines", line = list(color = "rgba(40, 40, 40, 0.35)", width = 2),
                     hoverinfo = "none", showlegend = FALSE)

    # the flight paths, colored by exit velocity
    fig <- add_trace(fig, x = paths$side, y = paths$out, z = paths$height, type = "scatter3d",
                     mode = "lines",
                     line = list(color = paths$ev, width = 5, cmin = ev_low, cmax = ev_high,
                                 colorscale = ev_scale,
                                 colorbar = list(title = "Exit velocity (mph)", len = 0.5)),
                     text = paths$info, hoverinfo = "text", showlegend = FALSE)

    # a dot where each ball lands, and how far left or right of center it lands
    side_text <- ifelse(d$land_side < 0,
                        paste0(round(-d$land_side), " feet left of center"),
                        paste0(round(d$land_side), " feet right of center"))
    fig <- add_trace(fig, x = d$land_side, y = d$land_out, z = 1.5, type = "scatter3d", mode = "markers",
                     marker = list(color = d$ev, size = 4, cmin = ev_low, cmax = ev_high,
                                   colorscale = ev_scale,
                                   line = list(color = "white", width = 1)),
                     text = paste0("Exit velocity: ", d$ev, " mph<br>",
                                   "Projected distance: ", round(d$landing), " feet<br>",
                                   "Lands ", side_text, " and ", round(d$land_out), " feet out<br>",
                                   d$result),
                     hoverinfo = "text", showlegend = FALSE)

    # when you hover over a flight path, it also says how far over, how far out and how high the ball is at that spot
    # plotly would copy this sentence onto every point, which makes the plot very large, so it is added once here
    # the flight paths are the second to last trace, just before the landing dots
    fig <- plotly_build(fig)
    path_trace <- length(fig$x$data) - 1
    fig$x$data[[path_trace]]$hovertemplate <- paste0("%{text}<br>At this spot: %{x:.0f} feet side to side (left is negative), ",
                                                      "%{y:.0f} feet out, %{z:.0f} feet high<extra></extra>")

    # the camera position
    eye <- switch(input$view,
                  behind = list(x = 0.3, y = -1.4, z = 0.8),
                  above = list(x = 0, y = -0.001, z = 2),
                  side = list(x = 2, y = 0, z = 0.2))

    # the plot has no perspective, so every foot is the same size and the side to side distances line up with the field
    # without perspective the plot comes out small, so the whole box is made 1.8 times bigger to fill the space
    projection_type <- "orthographic"
    height_stretch <- 1
    zoom <- 1.8

    # from above the height numbers are not useful, and from the side the side to side numbers are not useful
    # so those numbers are left off
    side_title <- ifelse(input$view == "side", "", "Side to side (feet, L is left field and R is right field)")

    # a short key in the corner that the flight paths cannot cover
    key <- paste0(f$name, ": ", f$left_line, " ft down the left line, ", f$center, " ft to center field, ",
                  f$right_line, " ft down the right line.<br>Bases 60 ft apart. ",
                  "Dashed rings: 100 and 150 ft from home plate. ",
                  "White lines: every 50 ft side to side.")

    # the three axes use the same feet scale: the box is as wide as the field is wide in feet, and so on
    layout(fig,
           scene = list(xaxis = list(title = side_title, range = c(-x_max, x_max),
                                     tickmode = "array", tickvals = x_ticks, ticktext = side_labels(x_ticks),
                                     showticklabels = input$view != "side",
                                     showgrid = FALSE, zeroline = FALSE, showbackground = FALSE),
                        yaxis = list(title = "Out from home plate (feet)", range = c(-30, y_max),
                                     tickmode = "array", tickvals = y_ticks, ticktext = y_ticks,
                                     showgrid = FALSE, zeroline = FALSE, showbackground = FALSE),
                        zaxis = list(title = "", range = c(0, z_max),
                                     tickmode = "array", tickvals = z_ticks, ticktext = paste(z_ticks, "ft high"),
                                     showticklabels = input$view != "above",
                                     showgrid = FALSE, zeroline = FALSE, showbackground = FALSE),
                        aspectmode = "manual",
                        aspectratio = list(x = zoom, y = zoom * (y_max + 30) / (2 * x_max),
                                           z = zoom * z_max * height_stretch / (2 * x_max)),
                        camera = list(eye = eye, projection = list(type = projection_type))),
           annotations = list(list(text = key, x = 0.01, y = 0.99, xref = "paper", yref = "paper",
                                   xanchor = "left", yanchor = "top", showarrow = FALSE, align = "left",
                                   font = list(size = 12, color = "#14231a"))),
           margin = list(l = 0, r = 0, b = 0, t = 0))
  })

  # the spray chart, which is the view from above
  output$plot_spray <- renderPlot({
    f <- field()
    d <- filtered()
    validate(need(nrow(d) > 0, "No hits match these choices."))

    x_max <- max(170, ceiling(max(abs(d$land_side)) / 10) * 10 + 10)
    y_max <- max(250, ceiling((f$center + 40) / 10) * 10, ceiling(max(d$land_out) / 10) * 10 + 10)
    over <- d[d$result == "Over the fence", ]

    # the white lines every 50 feet side to side, and the rings 100 and 150 feet from home plate
    x_lines <- seq(-300, 300, 50)
    x_lines <- x_lines[abs(x_lines) <= x_max]
    rings <- data.frame()
    for (r in ring_distances) rings <- rbind(rings, cbind(make_ring(r, f$fence_at), distance = r))

    ggplot(d, aes(x = land_side, y = land_out)) +
      geom_polygon(data = f$grass, aes(x = side, y = out), fill = "#5f9f4d", inherit.aes = FALSE) +
      geom_polygon(data = rbind(f$fence, f$track_inner[nrow(f$track_inner):1, ]), aes(x = side, y = out),
                   fill = "#b98557", inherit.aes = FALSE) +
      geom_polygon(data = infield_dirt, aes(x = side, y = out), fill = "#c8885a", inherit.aes = FALSE) +
      geom_polygon(data = pitching_circle, aes(x = side, y = out), fill = "#d69b6c", inherit.aes = FALSE) +
      geom_path(data = f$foul_lines, aes(x = side, y = out), color = "white", linewidth = 1, inherit.aes = FALSE) +
      geom_path(data = base_path, aes(x = side, y = out), color = "white", linewidth = 0.6, inherit.aes = FALSE) +
      geom_path(data = f$fence, aes(x = side, y = out), color = "#2f4a3a", linewidth = 1.5, inherit.aes = FALSE) +
      geom_point(data = bases, aes(x = side, y = out), shape = 22, fill = "white", color = "gray40",
                 size = 3, inherit.aes = FALSE) +
      geom_polygon(data = home_plate, aes(x = side, y = out), fill = "white", color = "gray40", inherit.aes = FALSE) +
      geom_vline(xintercept = x_lines, color = "white", alpha = 0.45, linewidth = 0.3) +
      geom_path(data = rings, aes(x = side, y = out, group = distance), color = "white",
                linetype = "dashed", linewidth = 0.5, inherit.aes = FALSE) +
      geom_point(aes(color = ev), size = 2.8, alpha = 0.85) +
      geom_point(data = over, aes(x = land_side, y = land_out), shape = 1, size = 4.5,
                 color = "black", stroke = 0.8, inherit.aes = FALSE) +
      geom_text(data = rbind(ring_labels, f$fence_labels, base_labels), aes(x = side, y = out, label = label),
                size = 3.8, color = "#14231a", inherit.aes = FALSE) +
      geom_text(data = f$field_names, aes(x = side, y = out, label = label),
                size = 4.2, color = "#14231a", fontface = "bold", inherit.aes = FALSE) +
      scale_color_gradientn(colors = ev_colors, limits = c(ev_low, ev_high), oob = scales::squish) +
      scale_x_continuous(breaks = x_lines, labels = side_labels(x_lines)) +
      scale_y_continuous(breaks = seq(0, 300, 50)) +
      coord_fixed(xlim = c(-x_max, x_max), ylim = c(-30, y_max), expand = FALSE) +
      labs(title = "Where the hits are projected to land",
           subtitle = paste0(f$name, ". The black rings are the ", nrow(over), " balls projected to go over the ",
                             input$fence_height, " foot fence. The dashed rings are 100 and 150 feet from home plate."),
           x = "Side to side (feet from the center line, L is left field and R is right field)", y = "Out from home plate (feet)",
           color = "Exit velocity (mph)") +
      theme_minimal() +
      theme(panel.background = element_rect(fill = "#b5cfa4", color = NA),
            panel.grid = element_blank())
  })

  # the player report

  # the hits for one period of the report: the chosen hitter between two dates
  # it uses the Session type and Leave out questionable readings boxes on the left, and the projections (field)
  report_hits <- function(dates) {
    req(input$fence_height)
    d <- projection()
    if (input$report_player != "all") d <- d[d$player == input$report_player, ]
    if (!is.na(dates[1])) d <- d[d$date >= dates[1], ]
    if (!is.na(dates[2])) d <- d[d$date <= dates[2], ]
    if (input$session_group != "All") d <- d[d$session_group == input$session_group, ]
    if (input$drop_bad) d <- d[!d$questionable, ]
    d$result <- fence_result(d, input$fence_height)
    d
  }

  report_a <- reactive(report_hits(input$report_dates_a))
  report_b <- reactive({
    req(input$report_compare)
    report_hits(input$report_dates_b)
  })

  # the biggest share in either period, so both charts use the same colors
  report_top <- reactive({
    top <- max(count_zones(report_a())$percent)
    if (input$report_compare) top <- max(top, count_zones(report_b())$percent)
    max(top, 1)
  })

  # the title of the report, with the hitter's name or ID
  output$report_heading <- renderUI({
    who <- "All hitters"
    if (input$report_player != "all") {
      if (input$show_names) {
        who <- str_to_title(input$report_player)
      } else {
        who <- player_ids[match(input$report_player, player_names)]
      }
    }
    h3(paste("Player report:", who))
  })

  # one chart for a single period, or two charts side by side when the compare box is ticked
  output$report_charts <- renderUI({
    if (input$report_compare) {
      fluidRow(column(6, plotOutput("report_plot_a", height = "560px")),
               column(6, plotOutput("report_plot_b", height = "560px")))
    } else {
      plotOutput("report_plot_a", height = "620px")
    }
  })

  output$report_plot_a <- renderPlot({
    d <- report_a()
    validate(need(nrow(d) > 0, "No hits match these choices for this period."))
    zones <- count_zones(d)
    subtitle <- paste0(period_text(input$report_dates_a), ". ", nrow(d), " balls. Foul balls: ",
                       round(zones$percent[zones$zone == "Foul ball"]), "%.")
    title <- ifelse(input$report_compare, "Period A: where the balls go", "Where the balls go")
    zone_chart(zones, field(), title, subtitle, report_top())
  })

  output$report_plot_b <- renderPlot({
    d <- report_b()
    validate(need(nrow(d) > 0, "No hits match these choices for this period."))
    zones <- count_zones(d)
    subtitle <- paste0(period_text(input$report_dates_b), ". ", nrow(d), " balls. Foul balls: ",
                       round(zones$percent[zones$zone == "Foul ball"]), "%.")
    zone_chart(zones, field(), "Period B: where the balls go", subtitle, report_top())
  })

  # a few sentences about each period
  output$report_words <- renderUI({
    words <- list(p(describe_zones(count_zones(report_a()), ifelse(input$report_compare, "Period A", "This period"))))
    if (input$report_compare) {
      words <- c(words, list(p(describe_zones(count_zones(report_b()), "Period B"))))
    }
    tagList(words)
  })

  # a small table of numbers for each period
  output$report_stats <- renderTable({
    stats <- data.frame(Measure = c("Balls hit in the air", "Average exit velocity (mph)", "Average launch angle (degrees)",
                                    "Average projected distance (feet)", "Longest projected distance (feet)",
                                    "Projected over the fence", "Projected to hit the fence"),
                        "Period A" = period_stats(report_a()),
                        check.names = FALSE)
    if (input$report_compare) stats[["Period B"]] <- period_stats(report_b())
    stats
  }, striped = TRUE, spacing = "m")

  # every zone, with the number of balls and the percent, and the change from period A to period B
  output$report_zone_table <- renderTable({
    a <- count_zones(report_a())
    zone_table <- data.frame(Zone = a$zone,
                             "Balls (period A)" = a$balls,
                             "Percent (period A)" = paste0(round(a$percent, 1), "%"),
                             check.names = FALSE)
    if (input$report_compare) {
      b <- count_zones(report_b())
      change <- round(b$percent - a$percent, 1)
      zone_table[["Balls (period B)"]] <- b$balls
      zone_table[["Percent (period B)"]] <- paste0(round(b$percent, 1), "%")
      zone_table[["Change (percentage points)"]] <- ifelse(change > 0, paste0("+", change), as.character(change))
    }
    zone_table
  }, striped = TRUE, spacing = "m")
}

shinyApp(ui, server)
