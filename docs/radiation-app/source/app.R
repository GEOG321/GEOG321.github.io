# GEOG 321 - Solar time and extraterrestrial irradiance
#
# An interactive app for Topics 4 and 5. It has two tabs:
#   1. What time is it?   clock time -> LST -> LMST -> LAT
#   2. K_Ex and daylength sunrise, sunset, daylength and irradiance
#
# The equations are the ones on the Topic 4 slides, and the functions have the
# same names as in the Topic 4 study question file.
#
# To try a change on your own computer, open this file in RStudio and click
# "Run App". To put the change on the website, see README.txt in this folder.
#
# Please use only the packages shiny and bslib (plus base R). They are built
# into the copy of R that runs in the browser, so the app starts faster.

library(shiny)
library(bslib)

# ---- 1. Settings you may want to change -------------------------------------

YEAR <- 2027      # any year that is not a leap year gives the same results
I0   <- 1366.5    # solar constant, W m-2 (Topic 4, Slide 36)

# Places in the menu. Longitude: west is negative. utc is STANDARD time.
# dst says which daylight saving rule sets the checkbox automatically.
places <- data.frame(
  name = c("Montreal, Canada", "Regina, Canada", "St. John's, Canada",
           "Quito, Ecuador", "London, UK", "Madrid, Spain", "Troms\u00f8, Norway",
           "Cape Town, South Africa", "\u00dcr\u00fcmqi, China"),
  lat  = c(45.5019, 50.45, 47.56, -0.18, 51.51, 40.42, 69.65, -33.92, 43.83),
  lon  = c(-73.5674, -104.62, -52.71, -78.47, -0.13, -3.70, 18.96, 18.42, 87.62),
  utc  = c(-5, -6, -3.5, -5, 0, 1, 1, 2, 8),
  dst  = c("canada", "none", "canada", "none", "europe", "europe", "europe",
           "none", "none")
)

# First and last day on daylight saving time in 2027. If a place stops changing
# its clocks, change its rule above to "none" (and its utc if needed).
dst_dates <- list(
  canada = as.Date(c("2027-03-14", "2027-11-06")),
  europe = as.Date(c("2027-03-28", "2027-10-30"))
)

# Sign of the equation of time.
#   FALSE: LAT = LMST + Delta T. This agrees with NOAA, the source of the
#          equation, and with real sunrise, solar noon and sunset times.
#   TRUE:  LAT = LMST - Delta T, as in the Topic 4 slides and answer keys before
#          they were corrected in December 2026.
# The text and graphs in the app follow this setting.
USE_SLIDE_SIGN <- FALSE

# ---- 2. Equations from the Topic 4 slides -----------------------------------

to_radians <- function(degrees) degrees * pi / 180
to_degrees <- function(radians) radians * 180 / pi

# Fractional year, in radians (Slide 12)
fractional_year <- function(DOY) 2 * pi / 365 * (DOY - 1)

# Solar declination, in radians (Slide 12)
declination <- function(gamma) {
  0.006918 - 0.399912 * cos(gamma) + 0.070257 * sin(gamma) -
    0.006758 * cos(2 * gamma) + 0.000907 * sin(2 * gamma) -
    0.002697 * cos(3 * gamma) + 0.00148 * sin(3 * gamma)
}

# Equation of time (Delta T_LAT), in minutes (Slide 24)
equation_of_time <- function(gamma) {
  229.18 * (0.000075 + 0.001868 * cos(gamma) - 0.032077 * sin(gamma) -
              0.014615 * cos(2 * gamma) - 0.040849 * sin(2 * gamma))
}

# Minutes to ADD to LMST to get LAT
LAT_correction <- function(DOY) {
  (if (USE_SLIDE_SIGN) -1 else 1) * equation_of_time(fractional_year(DOY))
}
eot_operator <- if (USE_SLIDE_SIGN) "\u2212" else "+"

# Earth-Sun distance factor (Rav/R)^2, no units (Slide 37)
distance_factor <- function(gamma) {
  1.00011 + 0.034221 * cos(gamma) + 0.001280 * sin(gamma) +
    0.000719 * cos(2 * gamma) + 0.000077 * sin(2 * gamma)
}

# sin(beta), which equals cos(Z) (Slide 17). latitude in degrees, LAT in hours
sin_altitude <- function(latitude, DOY, LAT) {
  delta <- declination(fractional_year(DOY))
  h     <- to_radians(15 * (12 - LAT))
  sin(to_radians(latitude)) * sin(delta) +
    cos(to_radians(latitude)) * cos(delta) * cos(h)
}

# The Earth-Sun distance factor, or 1 all year for a circular orbit
orbit_factor <- function(DOY, circular = FALSE) {
  if (circular) rep(1, length(DOY)) else distance_factor(fractional_year(DOY))
}

# Extraterrestrial irradiance, W m-2 (Slide 36). Zero when the sun is down.
K_Ex <- function(latitude, DOY, LAT, circular = FALSE) {
  I0 * orbit_factor(DOY, circular) * pmax(0, sin_altitude(latitude, DOY, LAT))
}

# Hour angle of sunrise and sunset, in radians. Setting sin(beta) = 0 on
# Slide 17 gives cos(h) = -tan(latitude) * tan(declination).
# 0 means the sun never rises, and pi means that it never sets.
sunset_angle <- function(latitude, DOY) {
  x <- -tan(to_radians(latitude)) * tan(declination(fractional_year(DOY)))
  acos(pmin(1, pmax(-1, x)))
}

daylength <- function(latitude, DOY) 2 * to_degrees(sunset_angle(latitude, DOY)) / 15

# K_Ex added up over the day, MJ m-2 day-1 (integral of the Slide 36 equation)
daily_total <- function(latitude, DOY, circular = FALSE) {
  h0    <- sunset_angle(latitude, DOY)
  phi   <- to_radians(latitude)
  delta <- declination(fractional_year(DOY))
  I0 * orbit_factor(DOY, circular) * 86400 / pi *
    (h0 * sin(phi) * sin(delta) + cos(phi) * cos(delta) * sin(h0)) / 1e6
}

# ---- 3. Small helpers -------------------------------------------------------

day_one <- as.Date(paste0(YEAR, "-01-01"))
midnight <- as.POSIXct(paste0(YEAR, "-01-01 00:00:00"), tz = "UTC")
to_DOY  <- function(date) as.integer(date - day_one) + 1L
to_date <- function(DOY) day_one + DOY - 1
nice_date <- function(date) paste(month.name[as.integer(format(date, "%m"))],
                                  as.integer(format(date, "%d")))

# Decimal hours as hours:minutes(:seconds), with a note if the day changes
show_time <- function(hours, seconds = TRUE, note = TRUE) {
  unit  <- if (seconds) 3600 else 60
  total <- round(hours * unit)
  day   <- floor(total / (24 * unit))
  total <- total %% (24 * unit)
  text <- if (seconds) {
    sprintf("%02d:%02d:%02d", total %/% 3600, (total %/% 60) %% 60, total %% 60)
  } else {
    sprintf("%02d:%02d", total %/% 60, total %% 60)
  }
  if (note) text <- paste0(text, ifelse(day < 0, " (day before)",
                                        ifelse(day > 0, " (next day)", "")))
  text
}

show_duration <- function(hours) {
  minutes <- round(hours * 60)
  sprintf("%d h %02d min", minutes %/% 60, minutes %% 60)
}

minus  <- "\u2212"
signed <- function(x, digits = 2) {
  x <- round(x, digits)
  paste0(ifelse(x < 0, minus, "+"), formatC(abs(x), format = "f", digits = digits))
}
plain <- function(x, digits = 2) {
  gsub("-", minus, formatC(round(x, digits), format = "f", digits = digits))
}
show_lat <- function(x) {
  paste0(trimws(formatC(abs(x), format = "fg", digits = 4)), "\u00b0",
         ifelse(x > 0, "N", ifelse(x < 0, "S", "")))
}

# Colours. Each kind of time keeps its colour in every graph.
col <- list(ink = "#1f2937", muted = "#5b6472", grid = "#e5e7eb",
            LST = "#5b5bd6", LMST = "#0f8a6d", LAT = "#d9480f",
            night = "#26324a", day = "#f59f00", compare = "#5b5bd6")
kex_colours <- hcl.colors(140, "Inferno")[35:134]

month_starts <- to_DOY(as.Date(sprintf("%d-%02d-01", YEAR, 1:12)))
month_axis <- function(labels = TRUE) {
  ends <- c(month_starts, 366)
  axis(1, at = ends, labels = FALSE, col = NA, col.ticks = "#9aa3af", tcl = -0.3)
  if (labels) axis(1, at = (head(ends, -1) + tail(ends, -1)) / 2,
                   labels = if (par("pin")[1] < 4.2) substr(month.abb, 1, 1) else month.abb, tick = FALSE, line = -0.4,
                   col.axis = col$muted, gap.axis = 0.2)
}
plot_style <- function(mar = c(3.4, 4.2, 1, 1)) {
  par(mar = mar, las = 1, cex = 1, cex.axis = 0.9, cex.lab = 0.95, bty = "n",
      fg = col$ink, col.axis = col$muted, col.lab = col$ink,
      mgp = c(2.7, 0.6, 0), tcl = -0.3)
}
x_title <- function(label) title(xlab = label, line = 1.9)
narrow <- function() par("pin")[1] < 2.8   # phone screens
y_axis <- function(...) axis(2, col = NA, col.ticks = NA, ...)

# ---- 4. Page ----------------------------------------------------------------

css <- "
body { color: #1f2937; }
.steps { display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: 12px; }
.step { background: #fff; border: 1px solid #dfe3e8; border-top: 5px solid var(--c);
        border-radius: 8px; padding: 12px 14px; }
.step h3 { font-size: 1rem; font-weight: 650; margin: 0; }
.step .big { font-size: 1.65rem; font-weight: 650; font-variant-numeric: tabular-nums;
             line-height: 1.3; }
.step .note { font-size: .8rem; font-weight: 400; color: #5b6472; }
.step .how { font-size: .86rem; background: #f3f5f8; border-radius: 6px; padding: 6px 8px;
             margin: 6px 0; font-variant-numeric: tabular-nums; }
.step p { font-size: .86rem; color: #4b5563; margin: 0; }
.stats { display: grid; grid-template-columns: repeat(3, 1fr); gap: 12px; }
@media (max-width: 700px) { .stats { grid-template-columns: repeat(2, 1fr); } }
.stat { background: #fff; border: 1px solid #dfe3e8; border-radius: 8px; padding: 10px 14px; }
.stat .name { font-size: .86rem; color: #4b5563; }
.stat .big { font-size: 1.4rem; font-weight: 650; font-variant-numeric: tabular-nums; }
.stat .note { font-size: .8rem; color: #5b6472; }
.readout { min-height: 1.6em; font-size: .88rem; color: #374151; margin: 4px 0 0; }
.help-text { font-size: .88rem; color: #4b5563; margin: 0 0 4px; }
details { border-top: 1px solid #e5e7eb; padding: 8px 0; }
details summary { cursor: pointer; }
details p { margin: 6px 0 0 1.1rem; color: #374151; }
.eq { font-family: Georgia, 'Times New Roman', serif; font-size: 1.05rem; }
.bslib-sidebar-layout > .sidebar .form-group { margin-bottom: .6rem; }
.gap { margin-top: 14px; }
"

try_this <- function(...) {
  items <- list(...)
  tagList(lapply(items, function(x) {
    tags$details(tags$summary(x[[1]]), tags$p(x[[2]]))
  }))
}

graph <- function(title, id, height, help = NULL, readout = NULL, ...) {
  card(
    card_header(title),
    card_body(
      gap = 0,
      if (!is.null(help)) tags$p(class = "help-text", help),
      plotOutput(id, height = height, ...),
      if (!is.null(readout)) tags$p(class = "readout", textOutput(readout, inline = TRUE))
    )
  )
}
hover_opts <- function(id) hoverOpts(id, delay = 120, delayType = "throttle")

controls <- sidebar(
  width = 290, open = list(desktop = "open", mobile = "closed"),
  selectInput("place", "Place", c(places$name, "My own location")),
  sliderInput("lat", "Latitude (\u00b0, south is negative)", -90, 90, places$lat[1], step = 0.5),
  layout_columns(
    col_widths = c(6, 6), gap = "8px",
    numericInput("lon", "Longitude (\u00b0)", places$lon[1], -180, 180, 0.5),
    numericInput("utc", "UTC offset (h)", places$utc[1], -12, 14, 0.5)
  ),
  tags$p(class = "help-text", "West is negative. The UTC offset is for standard time."),
  sliderInput("date", "Date", day_one, to_date(365), as.Date("2027-02-15"),
              timeFormat = "%b %d", ticks = FALSE),
  actionButton("play", "Play the year", class = "btn-sm btn-outline-secondary"),
  sliderInput("clock", "Time on the clock", midnight, midnight + 86400 - 300,
              midnight + 14 * 3600, step = 300, timeFormat = "%H:%M",
              timezone = "+0000", ticks = FALSE),
  checkboxInput("dst", "Clock is on daylight saving time (+1 h)", FALSE),
  tags$p(class = "help-text",
         "The app sets this box for the places in the menu. You can change it.")
)

time_tab <- nav_panel(
  "What time is it?", value = "time",
  div(
    style = "display:flex; flex-wrap:wrap; justify-content:space-between; gap: 4px 20px;",
    tags$p("One moment has several correct times. Start from the clock and make one correction at a time."),
    checkboxInput("hide", "Hide the answers so I can work them out first", FALSE, width = "auto")
  ),
  uiOutput("steps"),
  div(class = "gap"),
  graph("When is it noon?", "noon_plot", "300px",
        "The sun is highest at 12:00 LAT, every day and everywhere. The other times can miss it by minutes or even hours."),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    graph("LST to LMST: where are you in the time zone?", "zone_plot", "290px",
          "Each degree of longitude away from the standard meridian is worth 4 minutes."),
    graph("LMST to LAT: the equation of time", "eot_plot", "290px",
          "This correction depends only on the date. Click the graph to choose a date.",
          click = "eot_click")
  ),
  accordion(
    open = FALSE,
    accordion_panel(
      "Try this",
      try_this(
        list("Choose Montreal and hide the answers. Find LST, LMST and LAT for 14:00 on February 15 and for 08:00 on July 22. These are Topic 4, Questions 2 and 3.",
             "Uncheck the box to see each step and check your answers."),
        list("Leave the clock at 12:00 and move only the date. Which times change?",
             "Only LAT changes from day to day, because the equation of time depends on the date. LST and LMST stay the same, except for the one-hour jump when daylight saving time starts or ends."),
        list("Where in a time zone is LMST the same as LST?",
             "On the standard meridian (LSTM). West of it LMST is behind LST, and east of it LMST is ahead."),
        list("On which dates are LMST and LAT the same?",
             "Where the equation of time crosses zero: around April 15, June 14, September 2 and December 25."),
        list("\u00dcr\u00fcmqi uses the same clock as Beijing (UTC+8). What does the clock show there at solar noon?",
             "Between about 13:55 and 14:25, depending on the date. \u00dcr\u00fcmqi is about 32\u00b0 west of its standard meridian (120\u00b0E), and 32\u00b0 \u00d7 4 minutes is more than 2 hours.")
      )
    ),
    accordion_panel(
      "Equations",
      tags$p(class = "eq", HTML("LST = clock time \u2212 1 h (only during daylight saving time)")),
      tags$p(class = "eq", HTML("LSTM = 15\u00b0 \u00d7 UTC offset")),
      tags$p(class = "eq", HTML("LMST = LST + 4 min \u00d7 (longitude \u2212 LSTM)")),
      tags$p(class = "eq", HTML(paste("LAT = LMST", eot_operator, "&Delta;T<sub>LAT</sub>"))),
      tags$p(class = "eq", HTML("&Delta;T<sub>LAT</sub> = 229.18 [0.000075 + 0.001868 cos &gamma; \u2212 0.032077 sin &gamma; \u2212 0.014615 cos(2&gamma;) \u2212 0.040849 sin(2&gamma;)] minutes")),
      tags$p(class = "eq", HTML("&gamma; = 2&pi; (DOY \u2212 1) / 365")),
      tags$p(class = "help-text", "From the Topic 4 slides. DOY is the day of the year.")
    )
  )
)

kex_tab <- nav_panel(
  HTML("K<sub>Ex</sub> and daylength"), value = "kex",
  tags$p(HTML("K<sub>Ex</sub> is the short-wave irradiance on a flat surface at the top of the atmosphere. It depends only on where you are, the date and the time of day.")),
  uiOutput("stats"),
  div(class = "gap"),
  navset_card_underline(
    id = "map_tab",
    nav_panel(
      "One latitude, whole year", value = "one",
      tags$p(class = "help-text", textOutput("map_help", inline = TRUE)),
      plotOutput("hour_map", height = "380px", click = "hour_click",
                 hover = hover_opts("hour_hover")),
      tags$p(class = "readout", textOutput("hour_text", inline = TRUE))
    ),
    nav_panel(
      "All latitudes", value = "all",
      tags$p(class = "help-text", "Daily total for every latitude and date. Click the map to go to that latitude and date. The graph on the right adds up each latitude over the year."),
      layout_columns(
        col_widths = breakpoints(sm = 12, lg = c(8, 4)),
        plotOutput("lat_map", height = "380px", click = "lat_click",
                   hover = hover_opts("lat_hover")),
        plotOutput("year_by_lat", height = "380px", hover = hover_opts("year_hover"))
      ),
      tags$p(class = "readout", textOutput("lat_text", inline = TRUE))
    )
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    graph(textOutput("day_title", inline = TRUE), "day_plot", "340px",
          "The shaded area under the curve is the daily total.",
          "day_text", hover = hover_opts("day_hover")),
    graph(textOutput("year_title", inline = TRUE), "year_plot", "340px",
          "Click a graph to choose a date.", "year_text",
          click = "year_click", hover = hover_opts("year_plot_hover"))
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(6, 6)),
    card(card_body(
      selectInput("compare", "Compare with another latitude",
                  c("None" = "", "North Pole (90\u00b0N)" = 90, "Arctic Circle (66.5\u00b0N)" = 66.5,
                    "50\u00b0N" = 50, "Tropic of Cancer (23.5\u00b0N)" = 23.5, "Equator (0\u00b0)" = 0,
                    "Tropic of Capricorn (23.5\u00b0S)" = -23.5, "50\u00b0S" = -50,
                    "Antarctic Circle (66.5\u00b0S)" = -66.5, "South Pole (90\u00b0S)" = -90)),
      tags$p(class = "help-text", "The second latitude is drawn as a dashed line in the two graphs above.")
    )),
    card(card_body(
      radioButtons("orbit", "Shape of Earth's orbit", width = "100%",
                   c("Elliptical, as in the lecture equations" = "real",
                     "Circular, always the average distance" = "circular")),
      tags$p(class = "help-text", "Earth's real orbit is elliptical. Choose circular to see how much the distance to the Sun matters.")
    ))
  ),
  accordion(
    open = FALSE,
    accordion_panel(
      "Try this",
      try_this(
        list("Go to March 22 and move the latitude from 60\u00b0S to 60\u00b0N. What happens to the daylength?",
             "It stays close to 12 hours, because the declination is close to 0\u00b0. The daily total still changes a lot, because the sun is lower in the sky at high latitudes."),
        list("How much longer is the longest day in Montreal than the shortest?",
             "About 7 hours: 15 h 30 min around June 21 and 8 h 31 min around December 21."),
        list("On June 21, what is the lowest latitude where the sun never sets?",
             "About 66.5\u00b0N, the Arctic Circle. That is 90\u00b0 minus the declination. On the same day the sun never rises south of about 66.5\u00b0S."),
        list("At the Equator every day has 12 hours of daylight. Is the daily total the same all year?",
             "No. It is highest near the equinoxes, when the sun passes almost overhead at noon, and lowest in June. Look at the two graphs for the year together."),
        list("Switch between the elliptical and the circular orbit in early January, then in early July. What changes, and what does not?",
             "The irradiance changes by about +3.5% in January, when Earth is closest to the Sun, and by about \u22123.5% in July, when it is farthest away. Sunrise, sunset and daylength do not change, because they depend only on the angles.")
      )
    ),
    accordion_panel(
      "Equations",
      tags$p(class = "eq", HTML("sin &beta; = cos Z = sin &phi; sin &delta; + cos &phi; cos &delta; cos h")),
      tags$p(class = "eq", HTML("h = 15\u00b0 (12 \u2212 LAT)")),
      tags$p(class = "eq", HTML("K<sub>Ex</sub> = I<sub>0</sub> (R<sub>av</sub>/R)<sup>2</sup> cos Z, &nbsp; with I<sub>0</sub> = 1366.5 W m<sup>\u22122</sup>")),
      tags$p(HTML("At sunrise and sunset the sun is on the horizon, so sin &beta; = 0. Solving the first equation for h gives:")),
      tags$p(class = "eq", HTML("cos h<sub>0</sub> = \u2212tan &phi; tan &delta;")),
      tags$p(class = "eq", HTML("sunrise = 12 \u2212 h<sub>0</sub>/15\u00b0, &nbsp; sunset = 12 + h<sub>0</sub>/15\u00b0, &nbsp; daylength = 2 h<sub>0</sub>/15\u00b0")),
      tags$p(class = "help-text", "Sunrise and sunset are in LAT, and the app converts them to clock time. They are for the centre of the sun and no atmosphere. Published times are a few minutes earlier for sunrise and later for sunset, because air bends sunlight and they use the sun's upper edge.")
    )
  )
)

ui <- page_navbar(
  id = "tab", title = "GEOG 321: Sun and time", window_title = "GEOG 321: Sun and time",
  fillable = FALSE, lang = "en", sidebar = controls,
  header = tags$head(tags$style(HTML(css))),
  time_tab,
  kex_tab
)

# ---- 5. Calculations and graphs ---------------------------------------------

server <- function(input, output, session) {

  # -- Keep the controls in step with each other --
  observeEvent(input$place, {
    p <- places[places$name == input$place, ]
    if (nrow(p) == 1) {
      updateSliderInput(session, "lat", value = p$lat)
      updateNumericInput(session, "lon", value = p$lon)
      updateNumericInput(session, "utc", value = p$utc)
    }
  }, ignoreInit = TRUE)

  # Moving away from a listed place makes it "My own location"
  lapply(c("lat", "lon", "utc"), function(field) {
    observeEvent(input[[field]], {
      p <- places[places$name == input$place, ]
      if (nrow(p) == 1 && !isTRUE(abs(input[[field]] - p[[field]]) < 0.26 * (field == "lat") + 1e-6))
        updateSelectInput(session, "place", selected = "My own location")
    }, ignoreInit = TRUE)
  })

  # Daylight saving time for listed places
  observeEvent(list(input$place, input$date), {
    p <- places[places$name == input$place, ]
    if (nrow(p) == 1) {
      days <- dst_dates[[p$dst]]
      on <- !is.null(days) && input$date >= days[1] && input$date <= days[2]
      if (on != isTRUE(input$dst)) updateCheckboxInput(session, "dst", value = on)
    }
  })

  playing <- reactiveVal(FALSE)
  observeEvent(input$play, {
    playing(!playing())
    updateActionButton(session, "play", label = if (playing()) "Stop" else "Play the year")
  })
  observe({
    req(playing())
    invalidateLater(900)
    isolate(updateSliderInput(session, "date",
                              timeFormat = "%b %d",
                              value = to_date((to_DOY(input$date) + 6) %% 365 + 1)))
  })
  go_to_DOY <- function(x) {
    updateSliderInput(session, "date", timeFormat = "%b %d",
                      value = to_date(min(365, max(1, round(x)))))
  }

  # -- The current place and moment --
  # The slider moves in steps of 0.5 degrees, so listed places use their exact latitude
  latitude <- reactive({
    p <- places[places$name == input$place, ]
    if (nrow(p) == 1 && abs(p$lat - input$lat) < 0.26) p$lat else input$lat
  })
  now <- reactive({
    validate(need(is.finite(input$lon) && abs(input$lon) <= 180,
                  "Enter a longitude between -180 and 180."),
             need(is.finite(input$utc) && input$utc >= -12 && input$utc <= 14,
                  "Enter a UTC offset between -12 and 14."))
    DOY   <- to_DOY(input$date)
    clock <- as.numeric(difftime(input$clock, midnight, units = "hours"))
    dst   <- as.numeric(isTRUE(input$dst))
    LSTM  <- 15 * input$utc
    zone  <- 4 * (input$lon - LSTM)   # minutes
    eot   <- equation_of_time(fractional_year(DOY))   # minutes
    corr  <- LAT_correction(DOY)      # minutes
    LST   <- clock - dst
    LMST  <- LST + zone / 60
    LAT   <- LMST + corr / 60
    list(DOY = DOY, clock = clock, dst = dst, LSTM = LSTM, zone = zone, eot = eot, corr = corr,
         LST = LST, LMST = LMST, LAT = LAT,
         clock_from_LAT = function(x) x - corr / 60 - zone / 60 + dst)
  })
  circular <- reactive(input$orbit == "circular")

  # ---- Tab 1 ----
  output$steps <- renderUI({
    n <- now()
    hidden <- isTRUE(input$hide)
    value <- function(x) {
      if (hidden) return(div(class = "big", "?"))
      text <- strsplit(show_time(x), " (", fixed = TRUE)[[1]]
      div(class = "big", text[1],
          if (length(text) > 1) span(class = "note", paste0("(", text[2])))
    }
    step <- function(colour, title, time, how, what) {
      div(class = "step", style = paste0("--c:", colour), h3(title), time,
          div(class = "how", HTML(how)), p(what))
    }
    div(
      class = "steps", `aria-live` = "polite",
      step("#6b7280", "Clock time", div(class = "big", show_time(n$clock)),
           if (n$dst) "Daylight saving time" else "Standard time",
           "What your phone or watch shows."),
      step(col$LST, "1. Local standard time (LST)", value(n$LST),
           if (hidden) "Correct for daylight saving time" else
             if (n$dst) paste("Clock", minus, "1 h") else "Same as the clock",
           "The same everywhere in a time zone, all year."),
      step(col$LMST, "2. Local mean solar time (LMST)", value(n$LMST),
           if (hidden) "Correct for longitude" else
             paste0("LST + 4 min \u00d7 (", plain(input$lon), " ", minus, " (", plain(n$LSTM, 1), "))<br>= LST ",
                    sub("^(.)", "\\1 ", signed(n$zone)), " min"),
           "The sun is highest at 12:00 on average over the year."),
      step(col$LAT, "3. Local apparent time (LAT)", value(n$LAT),
           if (hidden) "Correct with the equation of time" else
             paste0("LMST ", eot_operator, " &Delta;T<sub>LAT</sub><br>= LMST ", eot_operator, " (",
                    signed(n$eot), ") min"),
           "The sun is highest at 12:00 every day. A sundial shows this time.")
    )
  })

  output$noon_plot <- renderPlot({
    n <- now()
    noon <- c(LST = 12 + n$dst, LMST = 12 + n$dst - n$zone / 60, LAT = n$clock_from_LAT(12))
    colours <- unlist(col[names(noon)])
    span <- range(noon, 12)
    pad  <- max(0.5, 0.35 * diff(span))
    x <- seq(span[1] - pad, span[2] + pad, length.out = 200)
    LAT <- x - n$dst + n$zone / 60 + n$corr / 60
    beta <- to_degrees(asin(sin_altitude(latitude(), n$DOY, LAT)))
    low <- min(beta); height <- max(diff(range(beta)), 0.5)
    plot_style(c(3.4, 4.2, 0.5, 1))
    plot(NA, xlim = range(x), ylim = c(low, low + 2.15 * height), xaxs = "i", yaxs = "i",
         axes = FALSE, xlab = "", ylab = "")
    x_title("Time on the clock")
    minutes <- diff(range(x)) * 60
    by <- if (minutes < 130) 10 else if (minutes < 260) 30 else 60
    ticks <- seq(ceiling(min(x) * 60 / by) * by, max(x) * 60, by = by) / 60
    axis(1, at = ticks, labels = show_time(ticks, FALSE, FALSE), col = NA, col.ticks = "#9aa3af")
    marks <- pretty(range(beta), 4); marks <- marks[marks <= max(beta) & marks >= low]
    abline(h = marks, col = col$grid)
    y_axis(at = marks, labels = paste0(gsub("-", minus, format(marks)), "\u00b0"))
    mtext("Solar altitude", 2, line = 2.9, at = low + height / 2, las = 0, cex = 0.95)
    polygon(c(x, rev(x)), c(beta, rep(low, length(x))), col = "#fff3d6", border = NA)
    lines(x, beta, lwd = 2.5, col = col$day)
    rows <- low + height * c(1.9, 1.6, 1.3)
    for (i in 1:3) {
      y_curve <- approx(x, beta, noon[i])$y
      segments(noon[i], low, noon[i], rows[i], col = colours[i], lwd = 2)
      points(noon[i], y_curve, pch = 21, bg = colours[i], col = "white", cex = 1.6, lwd = 2)
      right <- noon[i] < mean(range(x))
      time <- if (isTRUE(input$hide)) "?" else show_time(noon[i], TRUE, FALSE)
      label <- if (par("pin")[1] < 5) paste0(names(noon)[i], ": ", time) else
        paste0("12:00 ", names(noon)[i], " is ", time, " on the clock")
      bold <- if (i == 3) 2 else 1
      w <- strwidth(label, font = bold); h <- strheight(label, font = bold)
      gap <- strwidth("n") * 0.6 * (if (right) 1 else -1)
      rect(noon[i] + gap, rows[i] - h, noon[i] + gap + (if (right) w * 1.03 else -w * 1.03),
           rows[i] + h, col = "white", border = NA)
      points(noon[i], rows[i], pch = 19, col = colours[i], cex = 0.9)
      text(noon[i], rows[i], label, pos = if (right) 4 else 2, col = col$ink,
           font = bold, offset = 0.6)
    }
    if (max(beta) < 0) mtext("The sun is below the horizon all day on this date", 3, line = -1,
                             adj = 0.02, cex = 0.9, col = col$muted)
  }, res = 96, alt = reactive({
    n <- now()
    paste0("Solar altitude around noon against clock time. The sun is highest at 12:00 LAT, which is ",
           show_time(n$clock_from_LAT(12)), " on the clock.")
  }))

  output$zone_plot <- renderPlot({
    n <- now()
    reach <- max(15, abs(input$lon - n$LSTM) * 1.25)
    x <- n$LSTM + c(-reach, reach)
    plot_style(c(3.4, 4.2, 1, 1))
    plot(NA, xlim = x, ylim = 4 * c(-reach, reach), axes = FALSE, xaxs = "i",
         xlab = "", ylab = "LMST \u2212 LST (minutes)")
    x_title("Longitude")
    rect(n$LSTM - 7.5, -4 * reach, n$LSTM + 7.5, 4 * reach, col = "#eef1f5", border = NA)
    at <- pretty(4 * c(-reach, reach), 6)
    abline(h = at, col = col$grid)
    y_axis(at = at, labels = gsub("-", minus, format(at, trim = TRUE)))
    lon_at <- n$LSTM + seq(-90, 90, if (reach > 20) 15 else 5)
    lon_at <- lon_at[lon_at >= x[1] & lon_at <= x[2]]
    axis(1, at = lon_at, col = NA, col.ticks = "#9aa3af", gap.axis = 0.3,
         labels = paste0(abs(lon_at), "\u00b0", ifelse(lon_at < 0, "W", ifelse(lon_at > 0, "E", ""))))
    abline(h = 0, col = "#9aa3af")
    segments(n$LSTM, -4 * reach, n$LSTM, 4 * reach, col = col$LST, lwd = 2, lty = 2)
    lines(x, 4 * (x - n$LSTM), col = col$LMST, lwd = 2.5)
    text(n$LSTM, 3.6 * reach, if (narrow()) "LSTM" else "Standard meridian", pos = 2, col = col$ink, cex = 0.9)
    if (!narrow()) text(x[2], -3.75 * reach, "Shaded: 7.5\u00b0 each side", adj = 1,
         col = col$muted, cex = 0.8)
    segments(input$lon, 0, input$lon, n$zone, col = col$LMST, lwd = 1.5)
    points(input$lon, n$zone, pch = 21, bg = col$LMST, col = "white", cex = 2, lwd = 2)
    text(input$lon, n$zone, if (isTRUE(input$hide)) "You are here" else
           paste0("You: ", signed(n$zone, 1), " min"),
         pos = if (n$zone > 0) 2 else 4, offset = 0.9, font = 2, col = col$ink)
  }, res = 96, alt = reactive(paste0(
    "LMST minus LST increases by 4 minutes per degree of longitude to the east. At this longitude it is ",
    round(now()$zone, 1), " minutes.")))

  output$eot_plot <- renderPlot({
    n <- now()
    d <- 1:365
    e <- equation_of_time(fractional_year(d))
    plot_style(c(2.4, 4.2, 1, 1))
    plot(NA, xlim = c(1, 366), ylim = c(-20, 20), axes = FALSE, xaxs = "i", yaxs = "i",
         xlab = "", ylab = if (USE_SLIDE_SIGN) "LMST \u2212 LAT (minutes)" else "LAT \u2212 LMST (minutes)")
    abline(h = seq(-20, 20, 10), col = col$grid)
    polygon(c(1, d, 365), c(0, pmax(e, 0), 0), col = "#d5e3f7", border = NA)
    polygon(c(1, d, 365), c(0, pmin(e, 0), 0), col = "#fde3c8", border = NA)
    abline(h = 0, col = "#9aa3af")
    lines(d, e, lwd = 2.5, col = col$LAT)
    y_axis(at = seq(-20, 20, 10), labels = gsub("-", minus, seq(-20, 20, 10)))
    month_axis()
    text(8, 18, paste(if (narrow()) "Solar noon" else "Above 0: solar noon is", if (USE_SLIDE_SIGN) "after" else "before", "12:00 LMST"), adj = 0, cex = 0.82, col = col$muted)
    text(8, -18, paste(if (narrow()) "Solar noon" else "Below 0: solar noon is", if (USE_SLIDE_SIGN) "before" else "after", "12:00 LMST"), adj = 0, cex = 0.82, col = col$muted)
    segments(n$DOY, 0, n$DOY, n$eot, col = col$LAT, lwd = 1.5)
    points(n$DOY, n$eot, pch = 21, bg = col$LAT, col = "white", cex = 2, lwd = 2)
    text(n$DOY, n$eot, if (isTRUE(input$hide)) nice_date(input$date) else
           paste0(if (!narrow()) paste0(nice_date(input$date), ": "), signed(n$eot, 1), " min"),
         pos = if (n$DOY < 183) 4 else 2, offset = 0.9, font = 2, col = col$ink)
  }, res = 96, alt = reactive(paste0(
    "The equation of time over the year, between about -14 minutes in February and +16 minutes in early November. On ",
    nice_date(input$date), " it is ", round(now()$eot, 1), " minutes.")))
  observeEvent(input$eot_click, go_to_DOY(input$eot_click$x))

  # ---- Tab 2 ----
  sun <- reactive({
    n <- now()
    h0 <- to_degrees(sunset_angle(latitude(), n$DOY)) / 15   # hours from noon
    list(rise = 12 - h0, set = 12 + h0, length = 2 * h0,
         state = if (h0 <= 0) "down" else if (h0 >= 12) "up" else "normal")
  })

  output$stats <- renderUI({
    n <- now(); s <- sun()
    stat <- function(name, big, note) {
      div(class = "stat", div(class = "name", HTML(name)), div(class = "big", HTML(big)),
          div(class = "note", HTML(note)))
    }
    both <- function(name, LAT) {
      if (s$state == "up")   return(stat(name, "None", "The sun is up all day"))
      if (s$state == "down") return(stat(name, "None", "The sun is down all day"))
      stat(name, show_time(n$clock_from_LAT(LAT), FALSE, FALSE),
           paste0("on the clock (", show_time(LAT, FALSE, FALSE), " LAT)"))
    }
    noon_beta <- to_degrees(asin(sin_altitude(latitude(), n$DOY, 12)))
    unit <- function(x) paste0("<span style='font-size:.85rem;font-weight:400'> ", x, "</span>")
    div(
      class = "stats", `aria-live` = "polite",
      both("Sunrise", s$rise),
      both("Sunset", s$set),
      stat("Daylength", show_duration(s$length), paste(nice_date(input$date), "at", show_lat(latitude()))),
      stat("Solar altitude at noon", paste0(plain(noon_beta, 1), "\u00b0"),
           paste0("noon is ", show_time(n$clock_from_LAT(12), FALSE, FALSE), " on the clock")),
      stat("K<sub>Ex</sub> now",
           paste0(round(K_Ex(latitude(), n$DOY, n$LAT, circular())), unit("W m<sup>\u22122</sup>")),
           paste0(show_time(n$clock, FALSE, FALSE), " on the clock (", show_time(n$LAT, FALSE, FALSE), " LAT)")),
      stat("K<sub>Ex</sub> daily total",
           paste0(plain(daily_total(latitude(), n$DOY, circular()), 1),
                  unit("MJ m<sup>\u22122</sup> day<sup>\u22121</sup>")),
           "added up over the whole day")
    )
  })

  # Colour scale drawn above a map
  colour_bar <- function(limits, title) {
    u <- par("usr"); w <- diff(u[1:2]); h <- diff(u[3:4])
    x <- seq(u[2] - 0.42 * w, u[2], length.out = 101)
    y <- u[4] + h * c(0.035, 0.075)
    rect(x[-101], y[1], x[-1], y[2], col = kex_colours, border = NA, xpd = NA)
    text(x[c(1, 51, 101)], y[2], c(limits[1], mean(limits), limits[2]), pos = 3, offset = 0.25,
         cex = 0.8, col = col$muted, xpd = NA)
    text(x[1], mean(y), title, pos = 2, cex = 0.88, col = col$ink, xpd = NA)
  }

  output$map_help <- renderText(paste0(
    "Colour shows the irradiance at ", show_lat(latitude()),
    " for every hour of the year. Dark blue is night. Click the map to go to that date and time."))

  # Hour of day against day of year, at one latitude
  hour_steps <- seq(0.125, 23.875, 0.25)
  output$hour_map <- renderPlot({
    n <- now(); d <- 1:365
    z <- outer(d, hour_steps, function(d, t) K_Ex(latitude(), d, t, circular()))
    z[z <= 0] <- NA
    plot_style(c(2.4, 4.2, 3, 1))
    plot(NA, xlim = c(0.5, 365.5), ylim = c(0, 24), xaxs = "i", yaxs = "i", axes = FALSE,
         xlab = "", ylab = "Time of day (LAT)")
    rect(0.5, 0, 365.5, 24, col = col$night, border = NA)
    image(d, hour_steps, z, zlim = c(0, 1420), col = kex_colours, add = TRUE, useRaster = TRUE)
    h0 <- to_degrees(sunset_angle(latitude(), d)) / 15
    h0[h0 <= 0 | h0 >= 12] <- NA
    lines(d, 12 - h0, col = "white", lwd = 2); lines(d, 12 + h0, col = "white", lwd = 2)
    y_axis(at = seq(0, 24, 6), labels = sprintf("%02d:00", seq(0, 24, 6)))
    month_axis()
    tag <- function(x, y, label) {
      w <- strwidth(label, cex = 0.85) / 2 + 3; h <- strheight(label, cex = 0.85)
      rect(x - w, y - h, x + w, y + h, col = col$night, border = NA)
      text(x, y, label, col = "white", cex = 0.85)
    }
    if (all(is.finite(h0[c(60, 300)]))) {
      tag(300, max(1, 12 - h0[300] - 1.6), "Sunrise")
      tag(300, min(23, 12 + h0[300] + 1.6), "Sunset")
    }
    t <- n$LAT %% 24
    abline(v = n$DOY, h = t, col = "#ffffff90", lwd = 1)
    points(n$DOY, t, pch = 21, bg = "white", col = col$ink, cex = 1.8, lwd = 2)
    colour_bar(c(0, 1420), expression(K[Ex] ~ (W ~ m^-2)))
  }, res = 96, alt = reactive(paste0(
    "Map of extraterrestrial irradiance at ", show_lat(latitude()),
    " by day of year and time of day, with the times of sunrise and sunset.")))
  observeEvent(input$hour_click, {
    go_to_DOY(input$hour_click$x)
    n <- now()
    # Use the equation of time of the new date, so the point lands where you click
    d <- min(365, max(1, round(input$hour_click$x)))
    new_clock <- input$hour_click$y - LAT_correction(d) / 60 - n$zone / 60 + n$dst
    updateSliderInput(session, "clock", timeFormat = "%H:%M", timezone = "+0000",
                      value = midnight + round((new_clock %% 24) * 12) %% 288 * 300)
  })
  output$hour_text <- renderText({
    p <- input$hour_hover
    if (is.null(p)) return("Point at the map to read a value.")
    d <- min(365, max(1, round(p$x)))
    paste0(nice_date(to_date(d)), ", ", show_time(p$y, FALSE, FALSE), " LAT: ",
           round(K_Ex(latitude(), d, p$y, circular())), " W m\u207b\u00b2")
  })

  # Daily total for every latitude
  lats <- seq(-90, 90, 1)
  output$lat_map <- renderPlot({
    d <- 1:365
    z <- outer(d, lats, function(d, l) daily_total(l, d, circular()))
    z[z <= 1e-6] <- NA
    plot_style(c(2.4, 4.2, 3, 1))
    plot(NA, xlim = c(0.5, 365.5), ylim = c(-90, 90), xaxs = "i", yaxs = "i", axes = FALSE,
         xlab = "", ylab = "Latitude")
    rect(0.5, -90, 365.5, 90, col = col$night, border = NA)
    image(d, lats, z, zlim = c(0, 50), col = kex_colours, add = TRUE, useRaster = TRUE)
    contour(d, lats, replace(z, is.na(z), 0), levels = seq(10, 40, 10), add = TRUE,
            col = "#ffffffa0", labcex = 0.8, drawlabels = TRUE)
    y_axis(at = seq(-90, 90, 30), labels = show_lat(seq(-90, 90, 30)))
    month_axis()
    text(355, 80, "Polar night", col = "white", adj = 1, cex = 0.85)
    text(172, -80, "Polar night", col = "white", cex = 0.85)
    abline(v = to_DOY(input$date), h = latitude(), col = "#ffffff90")
    points(to_DOY(input$date), latitude(), pch = 21, bg = "white", col = col$ink, cex = 1.8, lwd = 2, xpd = NA)
    colour_bar(c(0, 50), expression("Daily total" ~ (MJ ~ m^-2)))
  }, res = 96, alt = "Map of the daily total of extraterrestrial irradiance by day of year and latitude.")
  observeEvent(input$lat_click, {
    go_to_DOY(input$lat_click$x)
    updateSliderInput(session, "lat", value = round(min(90, max(-90, input$lat_click$y))))
  })

  yearly_total <- function(l) vapply(l, function(l) sum(daily_total(l, 1:365, circular())), 0) / 1000
  output$year_by_lat <- renderPlot({
    y <- yearly_total(lats)
    plot_style(c(3.4, 3.4, 3, 1))
    plot(NA, xlim = c(0, 15), ylim = c(-90, 90), xaxs = "i", yaxs = "i", axes = FALSE, ylab = "",
         xlab = "")
    x_title(expression("Yearly total" ~ (GJ ~ m^-2)))
    abline(v = seq(0, 15, 5), col = col$grid)
    polygon(c(0, y, 0), c(-90, lats, 90), col = "#fff3d6", border = NA)
    lines(y, lats, lwd = 2.5, col = col$day)
    y_axis(at = seq(-90, 90, 30), labels = show_lat(seq(-90, 90, 30)))
    axis(1, at = seq(0, 15, 5), col = NA, col.ticks = "#9aa3af")
    here <- yearly_total(latitude())
    points(here, latitude(), pch = 21, bg = col$day, col = "white", cex = 2, lwd = 2, xpd = NA)
    text(here, max(-84, min(84, latitude())), plain(here, 1), pos = 2, offset = 0.9, font = 2)
  }, res = 96, alt = reactive(paste0("Yearly total of extraterrestrial irradiance by latitude. At ",
    show_lat(latitude()), " it is ", round(yearly_total(latitude()), 1), " GJ per square metre.")))
  output$lat_text <- renderText({
    p <- input$lat_hover; q <- input$year_hover
    if (!is.null(p)) {
      d <- min(365, max(1, round(p$x))); l <- round(p$y)
      paste0(show_lat(l), ", ", nice_date(to_date(d)), ": daily total ",
             plain(daily_total(l, d, circular()), 1), " MJ m\u207b\u00b2, daylength ",
             show_duration(daylength(l, d)))
    } else if (!is.null(q)) {
      l <- round(q$y)
      paste0(show_lat(l), ": yearly total ", plain(yearly_total(l), 1), " GJ m\u207b\u00b2")
    } else "Point at the map or the graph to read a value."
  })

  other <- reactive(if (nzchar(input$compare)) as.numeric(input$compare) else NULL)
  # Legend for the two graphs that can compare latitudes
  two_lines <- function() {
    top <- grconvertY(grconvertY(par("usr")[4], "user", "lines") + 1.7, "lines", "user")
    legend(par("usr")[1], top, c(show_lat(latitude()), show_lat(other())), lwd = 2.5, lty = c(1, 2),
           col = c(col$day, col$compare), bty = "n", cex = 0.88, horiz = TRUE,
           xpd = NA, text.col = col$ink)
  }

  output$day_title <- renderText(paste0(nice_date(input$date), " at ", show_lat(latitude())))
  output$day_plot <- renderPlot({
    n <- now(); s <- sun(); t <- seq(0, 24, 0.05)
    k <- K_Ex(latitude(), n$DOY, t, circular())
    plot_style(c(3.4, 4.4, 2, 1))
    plot(NA, xlim = c(0, 24), ylim = c(0, 1500), xaxs = "i", yaxs = "i", axes = FALSE,
         xlab = "", ylab = expression(K[Ex] ~ (W ~ m^-2)))
    x_title("Time of day (LAT)")
    if (s$state == "down") rect(0, 0, 24, 1500, col = "#e3e7ee", border = NA)
    if (s$state == "normal") {
      rect(c(0, s$set), 0, c(s$rise, 24), 1500, col = "#e3e7ee", border = NA)
    }
    abline(h = seq(0, 1500, 500), col = col$grid)
    polygon(c(0, t, 24), c(0, k, 0), col = "#fde8b4", border = NA)
    if (!is.null(other()))
      lines(t, K_Ex(other(), n$DOY, t, circular()), lwd = 2.5, lty = 2, col = col$compare)
    lines(t, k, lwd = 2.5, col = col$day)
    axis(1, at = seq(0, 24, 6), labels = sprintf("%02d:00", seq(0, 24, 6)), col = NA, col.ticks = "#9aa3af")
    y_axis(at = seq(0, 1500, 500))
    if (s$state == "normal") {
      abline(v = c(s$rise, s$set), col = col$muted, lwd = 1.5)
      text(s$rise, 1330, paste0("Sunrise\n", show_time(s$rise, FALSE, FALSE)), cex = 0.85,
           pos = if (s$rise > 6.2) 2 else 4)
      text(s$set, 1330, paste0("Sunset\n", show_time(s$set, FALSE, FALSE)), cex = 0.85,
           pos = if (s$set < 17.8) 4 else 2)
    } else {
      text(12, 1400, if (s$state == "up") "The sun does not set" else "The sun does not rise", cex = 0.9)
    }
    now_t <- n$LAT %% 24
    points(now_t, K_Ex(latitude(), n$DOY, now_t, circular()), pch = 21, bg = col$day,
           col = "white", cex = 2, lwd = 2, xpd = NA)
    if (!is.null(other())) two_lines()
  }, res = 96, alt = reactive(paste0("Extraterrestrial irradiance over the day on ", nice_date(input$date),
    " at ", show_lat(latitude()), ", with sunrise and sunset.")))
  output$day_text <- renderText({
    p <- input$day_hover
    if (is.null(p)) return("Point at the graph to read a value. The dot is the time on the clock.")
    paste0(show_time(p$x, FALSE, FALSE), " LAT: ",
           round(K_Ex(latitude(), now()$DOY, p$x, circular())), " W m\u207b\u00b2",
           if (!is.null(other())) paste0("  (", show_lat(other()), ": ",
             round(K_Ex(other(), now()$DOY, p$x, circular())), ")"))
  })

  output$year_title <- renderText(paste0("The whole year at ", show_lat(latitude())))
  output$year_plot <- renderPlot({
    d <- 1:365; today <- to_DOY(input$date)
    panel <- function(f, ylim, at, ylab, months) {
      plot(NA, xlim = c(1, 366), ylim = ylim, xaxs = "i", yaxs = "i", axes = FALSE, xlab = "", ylab = ylab)
      abline(h = at, col = col$grid)
      abline(v = today, col = "#9aa3af")
      if (!is.null(other())) lines(d, f(other(), d), lwd = 2.5, lty = 2, col = col$compare, xpd = NA)
      lines(d, f(latitude(), d), lwd = 2.5, col = col$day, xpd = NA)
      points(today, f(latitude(), today), pch = 21, bg = col$day, col = "white", cex = 1.9, lwd = 2, xpd = NA)
      y_axis(at = at); month_axis(months)
    }
    plot_style(); par(mfrow = c(2, 1), cex = 1)
    par(mar = c(1.2, 4.4, 2, 1))
    panel(function(l, d) daily_total(l, d, circular()), c(0, 50), seq(0, 50, 10),
          expression("Total" ~ (MJ ~ m^-2)), FALSE)
    if (!is.null(other())) two_lines()
    par(mar = c(2.4, 4.4, 0.8, 1))
    panel(daylength, c(0, 24), seq(0, 24, 6), "Daylength (h)", TRUE)
  }, res = 96, alt = reactive(paste0("Daily total of extraterrestrial irradiance and daylength over the year at ",
    show_lat(latitude()), ".")))
  observeEvent(input$year_click, go_to_DOY(input$year_click$x))
  output$year_text <- renderText({
    p <- input$year_plot_hover
    d <- if (is.null(p)) to_DOY(input$date) else min(365, max(1, round(p$x)))
    one <- function(l) paste0(plain(daily_total(l, d, circular()), 1), " MJ m\u207b\u00b2, ",
                              show_duration(daylength(l, d)))
    paste0(nice_date(to_date(d)), ": ", one(latitude()),
           if (!is.null(other())) paste0("  (", show_lat(other()), ": ", one(other()), ")"))
  })
}

shinyApp(ui, server)
