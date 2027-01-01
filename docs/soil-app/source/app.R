# GEOG 321 - Soil thermal properties and soil temperature waves
#
# An interactive app for Topics 10, 11 and 12. It has two tabs:
#   1. Soil thermal properties   C, k, kappa and mu, and what changes them
#   2. Temperature waves         how the surface wave moves down into the soil
#
# To try a change on your own computer, open this file in RStudio and click
# "Run App". To put the change on the website, see README.txt in this folder.
#
# Please use only the packages shiny and bslib (plus base R). They are built
# into the copy of R that runs in the browser, so the app starts faster.

library(shiny)
library(bslib)

# ---- 1. Settings you may want to change -------------------------------------

# Dry and saturated soils: Oke (1987), Boundary Layer Climates, 2nd ed., Table 2.1, p. 44
#   porosity: pore space, %;  k: conductivity, W m-1 K-1;  C: heat capacity, MJ m-3 K-1
oke <- data.frame(
  row.names = c("sandy", "clay", "peat"),
  name      = c("Sandy soil", "Clay soil", "Peat soil"),
  porosity  = c(40, 40, 80),
  k_dry     = c(0.30, 0.25, 0.06), k_sat = c(2.20, 1.58, 0.50),
  C_dry     = c(1.28, 1.42, 0.58), C_sat = c(2.96, 3.10, 4.02)
)
# Water and still air, also from Oke, Table 2.1
k_water <- 0.57; C_water <- 4.18

# Soils in the menu. All values are in %.
#   porosity: pore space in the soil (Oke, Table 2.1; mineral soil: Topic 10, Slide 16)
#   organic:  organic matter in the solid part of the soil
#   sand:     kind of minerals, from 0 (as in Oke's clay soil) to 100 (as in the sandy soil)
soils <- data.frame(
  name     = c("Mineral soil", "Sandy soil", "Clay soil", "Peat soil"),
  porosity = c(55, 40, 40, 80),
  organic  = c(0, 0, 0, 100),
  sand     = c(50, 100, 0, 0)
)
MIX <- "My own mix"

# When the surface is warmest: 13:00 (Topic 12, Slide 29), mid-July, and
# a quarter of the way through a 15-minute cycle.
# unit and time_unit are the number of metres and seconds in one step of the axes.
periods <- list(
  day = list(name = "Daily", P = 86400, peak = 13 * 3600, unit = 0.01, depth_unit = "cm",
             zmax = 60, depths = c(5, 10, 20, 30), time_unit = 3600, tmax = 24),
  year = list(name = "Annual", P = 365.25 * 86400, peak = 196 * 86400, unit = 1, depth_unit = "m",
              zmax = 12, depths = c(1, 2, 4, 6), time_unit = 86400, tmax = 365.25),
  cloud = list(name = "15 minutes", P = 900, peak = 225, unit = 0.01, depth_unit = "cm",
               zmax = 6, depths = c(0.5, 1, 2, 3), time_unit = 60, tmax = 15)
)

# ---- 2. Equations -----------------------------------------------------------

# The solid part of each soil, worked out from Oke's table.
# Heat capacity: a dry soil is solids and air, and the air is too small to matter.
# Conductivity: from the equation for k_sat below, solved for the solids.
solids <- local({
  P <- oke$porosity / 100
  data.frame(row.names = rownames(oke), C = oke$C_dry / (1 - P),
             k = (oke$k_sat / k_water^P)^(1 / (1 - P)))
})

# A mean of the sandy, clay and peat values x. fo: organic part of the solids,
# sand: kind of minerals (both from 0 to 1). geometric = TRUE for conductivity.
blend <- function(x, fo, sand, geometric = FALSE) {
  if (geometric) return(exp(blend(log(x), fo, sand)))
  (1 - fo) * (sand * x[1] + (1 - sand) * x[2]) + fo * x[3]
}

# Heat capacity, J m-3 K-1 (Topic 10, Slide 14; Oke, Appendix A2, p. 375). P: porosity
heat_capacity <- function(P, theta_w, fo, sand) {
  1e6 * ((1 - P) * blend(solids$C, fo, sand) + theta_w * C_water)
}

# Thermal conductivity, W m-1 K-1. Oke gives values for dry and saturated soil and
# the shape of the curve (Fig. 2.5a), but no equation for the soils in between. This
# is the equation of Cote and Konrad (2005), Canadian Geotechnical Journal 42,
# 443-458, set to Oke's values: k goes from k_dry to k_sat as the pores fill.
# Chosen because it fits best. Compared with 42 measurements read from Fig. 2 in
# Ochsner et al. (2001), with the k of the solids fitted for each soil, the typical
# error was 0.10 W m-1 K-1. The de Vries (1963) model had 0.14, and was too high in
# dry soil, as Ochsner et al. also found.
conductivity <- function(P, theta_w, fo, sand) {
  k_sat <- blend(solids$k, fo, sand, geometric = TRUE)^(1 - P) * k_water^P
  # Oke's dry value, moved from Oke's porosity to P. The slopes 1.20 (mineral) and
  # 0.87 (organic) are from Cote and Konrad.
  slope <- c(1.20, 1.20, 0.87)
  k_dry <- blend(oke$k_dry * 10^(slope * oke$porosity / 100), fo, sand, geometric = TRUE) *
    10^(-blend(slope, fo, sand) * P)
  # How quickly k rises when the first water is added (Cote and Konrad): 3.55 for
  # fine and medium sand, 1.90 for silt and clay, 0.60 for organic soil
  shape <- blend(c(3.55, 1.90, 0.60), fo, sand)
  S  <- theta_w / P                              # part of the pores that is full
  Ke <- shape * S / (1 + (shape - 1) * S)        # 0 when dry, 1 when saturated
  k_dry + (k_sat - k_dry) * Ke
}

# All four properties of a soil. s has porosity, organic, sand (%) and theta
properties <- function(s) {
  P  <- s$porosity / 100; fo <- s$organic / 100; sand <- s$sand / 100
  w  <- pmin(s$theta, P)
  m  <- (1 - P) * (1 - fo); o <- (1 - P) * fo; a <- P - w
  C  <- heat_capacity(P, w, fo, sand)
  k  <- conductivity(P, w, fo, sand)
  list(theta_m = m, theta_o = o, theta_w = w, theta_a = a, C = C, k = k,
       kappa = k / C,           # thermal diffusivity, m2 s-1 (Topic 10, Slide 28)
       mu    = sqrt(k * C))     # thermal admittance, J m-2 K-1 s-1/2 (Topic 11, Slide 19)
}

angular_frequency <- function(P) 2 * pi / P                       # Topic 12, Slide 21
damping_depth <- function(kappa, omega) sqrt(2 * kappa / omega)   # Topic 12, Slide 26
time_lag <- function(z, kappa, omega) z * sqrt(1 / (2 * omega * kappa))  # Slide 28, s

# Temperature at depth z (m) and time t (s) (Topic 12, Slide 25). t_peak is the
# time when the surface is warmest, a quarter of a period after the wave starts.
wave <- function(z, t, mean, amplitude, kappa, P, t_peak) {
  omega <- angular_frequency(P); D <- damping_depth(kappa, omega)
  mean + amplitude * exp(-z / D) * sin(omega * (t - t_peak + P / 4) - z / D)
}

# Amplitude of the surface wave when soil and air share the heat supply H
# (W m-2). Each one takes heat in proportion to its admittance (Topic 11,
# Slide 29). A wave of amplitude A needs a heat flux of A * mu * sqrt(omega).
shared_amplitude <- function(H, mu_soil, mu_air, omega) H / ((mu_soil + mu_air) * sqrt(omega))

# ---- 3. Small helpers -------------------------------------------------------

minus <- "\u2212"
num <- function(x, digits = 2) gsub("-", minus, formatC(round(x, digits), format = "f", digits = digits))
sig <- function(x, digits = 3) {
  text <- trimws(formatC(signif(x, digits), format = "fg", digits = digits, flag = "#"))
  sub("\\.$", "", gsub("-", minus, text))
}
temp <- function(x) paste0(num(x, 1), "\u00b0C")

show_lag <- function(s) {
  m <- round(s / 60)
  if (s >= 2 * 86400) paste(num(s / 86400, 0), "days")
  else if (m >= 60) sprintf("%d h %02d min", m %/% 60, m %% 60)
  else if (s >= 600) paste(m, "min")
  else sprintf("%d min %02d s", round(s) %/% 60, round(s) %% 60)
}
# A time (s) within the period, as text
show_when <- function(s, p) {
  s <- s %% periods[[p]]$P
  if (p == "day") { m <- round(s / 60) %% 1440; sprintf("%02d:%02d", m %/% 60, m %% 60) }
  else if (p == "year") { d <- as.Date("2027-01-01") + floor(s / 86400) %% 365
    paste(month.name[as.integer(format(d, "%m"))], as.integer(format(d, "%d"))) }
  else sprintf("%d min %02d s", floor(s) %/% 60, floor(s) %% 60)
}

col <- list(ink = "#1f2937", muted = "#5b6472", grid = "#e5e7eb", soil = "#b4530a",
            compare = "#5b5bd6", mineral = "#b9a58a", organic = "#6b4a2f",
            water = "#3b8fd4", air = "#eaf2f8")
depth_colours <- c("#8a3a05", "#c8641c", "#e39a5c", "#eec39b")
heat_colours <- hcl.colors(120, "Blue-Red 3")

plot_style <- function(mar = c(3.4, 4.2, 1, 1)) {
  par(mar = mar, las = 1, cex = 1, cex.axis = 0.9, cex.lab = 0.95, bty = "n",
      fg = col$ink, col.axis = col$muted, col.lab = col$ink,
      mgp = c(2.7, 0.6, 0), tcl = -0.3)
}
x_title <- function(label) title(xlab = label, line = 1.9)
x_axis <- function(...) axis(1, col = NA, col.ticks = "#9aa3af", ...)
y_axis <- function(at, ...) axis(2, at = at, labels = gsub("-", minus, format(at, trim = TRUE)), col = NA, col.ticks = NA, ...)
dot <- function(x, y, colour, ...) points(x, y, pch = 21, bg = colour, col = "white", cex = 1.9, lwd = 2, xpd = NA, ...)
legend_top <- function(labels, colours, lty = 1, lwd = 2.5) {
  top <- grconvertY(grconvertY(par("usr")[4], "user", "lines") + 1.7, "lines", "user")
  legend(par("usr")[1], top, labels, lwd = lwd, lty = lty, col = colours, bty = "n",
         cex = 0.85, horiz = TRUE, xpd = NA, text.col = col$ink, seg.len = 1.6, x.intersp = 0.6,
         text.width = strwidth(labels, cex = 0.85) * 1.08)
}

# A drawing of soil grains with water in the pores. Water fills the narrowest
# spaces first, which are the places where the grains touch (Topic 10, Slide 25).
sketch <- local({
  nx <- 280; ny <- 280; r <- 27.5
  g <- expand.grid(i = 0:5, j = 0:5)
  gx <- g$i * 56; gy <- g$j * 56 - 12
  x <- rep(1:nx, ny); y <- rep(1:ny, each = nx)
  d <- sqrt(outer(x, gx, "-")^2 + outer(y, gy, "-")^2) - r
  first <- max.col(-d, ties.method = "first")
  d1 <- d[cbind(seq_along(x), first)]
  d[cbind(seq_along(x), first)] <- Inf
  d2 <- d[cbind(seq_along(x), max.col(-d, ties.method = "first"))]
  pore <- d1 > 0
  rank <- rep(NA_real_, length(x))
  rank[pore] <- rank(d1[pore] + d2[pore], ties.method = "first") / sum(pore)
  # A fixed random order decides which grains turn organic first
  order <- c(14, 9, 23, 5, 18, 27, 2, 21, 12, 30, 7, 16, 25, 10, 20, 4, 29, 13, 8, 24, 1, 17, 11, 28, 3, 22, 15, 6, 26, 19)
  order <- c(order, setdiff(seq_along(gx), order))
  list(nx = nx, ny = ny, pore = pore, rank = rank, grain = first, place = match(seq_along(gx), order))
})

# ---- 4. Page ----------------------------------------------------------------

css <- "
body { color: #1f2937; }
.stats { display: grid; grid-template-columns: repeat(4, 1fr); gap: 12px; }
.stats.six { grid-template-columns: repeat(3, 1fr); }
@media (max-width: 1100px) { .stats { grid-template-columns: repeat(2, 1fr); } }
@media (max-width: 700px) { .stats.six { grid-template-columns: repeat(2, 1fr); } }
.stat { background: #fff; border: 1px solid #dfe3e8; border-radius: 8px; padding: 10px 14px; }
.stat .name { font-size: .86rem; color: #4b5563; }
.stat .big { font-size: 1.4rem; font-weight: 650; font-variant-numeric: tabular-nums; line-height: 1.35; }
.stat .unit { font-size: .82rem; font-weight: 400; }
.stat .note { font-size: .8rem; color: #5b6472; }
.stat .other { font-size: .84rem; color: #4a4ac0; font-variant-numeric: tabular-nums; }
.readout { min-height: 1.6em; font-size: .88rem; color: #374151; margin: 4px 0 0; }
.help-text { font-size: .88rem; color: #4b5563; margin: 0 0 4px; }
details { border-top: 1px solid #e5e7eb; padding: 8px 0; }
details summary { cursor: pointer; }
details p { margin: 6px 0 0 1.1rem; color: #374151; }
.eq { font-family: Georgia, 'Times New Roman', serif; font-size: 1.05rem; }
.bslib-sidebar-layout > .sidebar .form-group { margin-bottom: .6rem; }
.gap { margin-top: 14px; }
.materials td, .materials th { padding: 3px 18px 3px 0; font-size: .9rem; }
.sources td, .sources th { padding: 6px 18px 6px 0; font-size: .88rem; vertical-align: top; border-bottom: 1px solid #e5e7eb; }
.sources { margin-bottom: 14px; }
h4.small-title { font-size: .95rem; font-weight: 650; margin: 16px 0 6px; }
.materials td + td, .materials th + th { text-align: right; }
"

try_this <- function(...) {
  tagList(lapply(list(...), function(x) tags$details(tags$summary(x[[1]]), tags$p(HTML(x[[2]])))))
}
eq <- function(...) tags$p(class = "eq", HTML(paste0(...)))
help <- function(...) tags$p(class = "help-text", ...)
hover_opts <- function(id) hoverOpts(id, delay = 120, delayType = "throttle")
graph <- function(title, id, height, help_text = NULL, readout = NULL, ...) {
  card(card_header(title), card_body(gap = 0,
    if (!is.null(help_text)) help(help_text),
    plotOutput(id, height = height, ...),
    if (!is.null(readout)) tags$p(class = "readout", textOutput(readout, inline = TRUE))))
}

controls <- sidebar(
  width = 290, open = list(desktop = "open", mobile = "closed"),
  selectInput("soil", "Soil", c(soils$name, MIX)),
  sliderInput("theta", HTML("Water content &theta;<sub>w</sub> (m<sup>3</sup> m<sup>\u22123</sup>)"),
              0, 0.55, 0.2, step = 0.01, ticks = FALSE),
  sliderInput("porosity", "Porosity (% of the soil volume)", 30, 90, 55, step = 1, ticks = FALSE),
  sliderInput("organic", "Organic matter (% of the solids)", 0, 100, 0, step = 5, ticks = FALSE),
  sliderInput("sand", "Minerals: from clay (0) to sandy (100)", 0, 100, 50, step = 5, ticks = FALSE),
  help("Sand has a lot of quartz, which conducts heat well."),
  selectInput("compare", "Compare with (dashed)",
              c("Nothing" = "none", "The same soil, dry" = "dry", "The same soil, saturated" = "wet",
                setNames(soils$name, paste0(soils$name, ", same water")),
                "The soil I saved" = "saved"), selected = "Peat soil"),
  actionButton("save", "Save this soil to compare", class = "btn-sm btn-outline-secondary")
)

# Oke's values next to the app's, worked out by the app itself
oke_table <- local({
  rows <- lapply(seq_len(nrow(oke)), function(i) {
    b <- oke[i, ]; s <- as.list(soils[soils$name == b$name, -1])
    lapply(c("dry", "sat"), function(state) {
      p <- properties(modifyList(s, list(theta = if (state == "dry") 0 else b$porosity / 100)))
      tags$tr(tags$td(paste0(b$name, if (state == "dry") ", dry" else ", saturated")),
              tags$td(num(b[[paste0("k_", state)]], 2)), tags$td(num(p$k, 2)),
              tags$td(num(b[[paste0("C_", state)]], 2)), tags$td(num(p$C / 1e6, 2)))
    })
  })
  tags$table(class = "materials",
             tags$tr(lapply(c("Soil", "k, Oke", "k, app", "C, Oke", "C, app"), tags$th)), rows,
             tags$tr(tags$td("Water"), tags$td(k_water), tags$td(k_water), tags$td(C_water), tags$td(C_water)))
})

# What the app uses, and where it comes from
source_row <- function(what, used, from) tags$tr(tags$td(HTML(what)), tags$td(HTML(used)), tags$td(HTML(from)))
source_table <- function(...) {
  tags$table(class = "sources", tags$tr(tags$th("What"), tags$th("What the app uses"), tags$th("Source")), ...)
}
chapter <- "<a href='https://open.library.okstate.edu/rainorshine/chapter/13-2-soil-thermal-properties/' target='_blank' rel='noopener'>Ochsner, <i>Rain or Shine</i>, Section 13.2</a>"

properties_tab <- nav_panel(
  "Soil thermal properties", value = "properties",
  tags$p("A soil is a mix of minerals, organic matter, water and air. The mix decides how the soil stores and conducts heat. Change the soil on the left and watch the four properties."),
  uiOutput("property_stats"),
  div(class = "gap"),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(4, 8)),
    card(card_header("What is in this soil?"), card_body(gap = 0,
      plotOutput("mix_plot", height = "215px"),
      help(class = "gap", "Where the water is (a sketch, not to scale):"),
      plotOutput("grain_plot", height = "215px"),
      tags$p(class = "readout", textOutput("grain_text", inline = TRUE)))),
    card(card_header("What changes the properties?"), card_body(gap = 0,
      radioButtons("feature", "Show the effect of", inline = TRUE,
                   c("Water content" = "theta", "Porosity" = "porosity",
                     "Organic matter" = "organic", "Clay to sandy" = "sand")),
      help("Each graph changes one feature and keeps the others as they are on the left. Click a graph to go to that value."),
      layout_columns(
        col_widths = breakpoints(xs = 12, sm = c(6, 6)), gap = "4px",
        plotOutput("curve_C", height = "240px", click = "click_C"),
        plotOutput("curve_k", height = "240px", click = "click_k"),
        plotOutput("curve_kappa", height = "240px", click = "click_kappa"),
        plotOutput("curve_mu", height = "240px", click = "click_mu")),
      tags$p(class = "readout", textOutput("curve_text", inline = TRUE))))
  ),
  accordion(
    open = FALSE,
    accordion_panel("Try this", try_this(
      list("Choose the mineral soil and move the water content from 0 to saturated. Which property rises in a straight line, and which does not?",
           "The heat capacity C rises in a straight line, by 0.418 MJ m<sup>\u22123</sup> K<sup>\u22121</sup> for every 0.1 of water. The conductivity k rises quickly at first and then more slowly. The first water collects where the grains touch and makes bridges for the heat."),
      list("In the mineral soil, why does the diffusivity \u03ba rise and then fall as the soil gets wetter?",
           "\u03ba = k / C. In a dry soil, a little water raises k faster than C, so \u03ba rises. In a wet soil, k rises slowly but C keeps rising at the same rate, so \u03ba falls."),
      list("A dry mineral soil has a porosity of 55%. What is its heat capacity, and what is it after the soil is saturated? (Topic 10, Questions 2 and 3)",
           "The app gives 1.01 MJ m<sup>\u22123</sup> K<sup>\u22121</sup> when dry and 3.31 MJ m<sup>\u22123</sup> K<sup>\u22121</sup> when saturated. The pores hold air when the soil is dry and water when it is saturated."),
      list("Compare a dry peat soil with a dry sandy soil. Which one is the better insulator?",
           "The peat. Its k is five times lower, because it is mostly air and because organic matter conducts heat poorly."),
      list("Show the effect of porosity. What happens to k when a soil is packed down and loses pore space?",
           "k goes up. There is less air, and the grains touch in more places.")
    )),
    accordion_panel("Equations and values",
      eq("C = &theta;<sub>m</sub>C<sub>m</sub> + &theta;<sub>o</sub>C<sub>o</sub> + &theta;<sub>w</sub>C<sub>w</sub> &nbsp; (heat capacity; the part from air is too small to matter)"),
      eq("&kappa; = k / C &nbsp; (thermal diffusivity)"),
      eq("&mu; = &radic;(k C) &nbsp; (thermal admittance)"),
      eq("k = k<sub>dry</sub> + (k<sub>sat</sub> \u2212 k<sub>dry</sub>) K<sub>e</sub> &nbsp; (thermal conductivity)"),
      eq("K<sub>e</sub> = aS / [1 + (a \u2212 1)S], &nbsp; S = &theta;<sub>w</sub> / P"),
      eq("k<sub>sat</sub> = k<sub>solid</sub><sup>1 \u2212 P</sup> k<sub>w</sub><sup>P</sup>, &nbsp; k<sub>dry</sub> = b 10<sup>\u2212cP</sup>"),
      help("P is the porosity. k_dry and k_sat are set to the values in Oke's textbook, through k_solid and b. a says how quickly k rises with the first water: 3.55 for sand, 1.90 for silt and clay, 0.60 for organic soil. c is 1.20 in mineral soil and 0.87 in organic soil."),
      oke_table,
      help("k is in W m\u207b\u00b9 K\u207b\u00b9 and C in MJ m\u207b\u00b3 K\u207b\u00b9. Porosity is 40% for the sandy and clay soils and 80% for peat.")),
    accordion_panel("Sources",
      help("Values from Oke's textbook come first. Where it has none, the app uses the next best source."),
      source_table(
        source_row("k and C of dry and saturated sandy, clay and peat soil", "The values under \u201cEquations and values\u201d", "<b>Oke (1987)</b>, Table 2.1"),
        source_row("k and C of water", "0.57 W m<sup>\u22121</sup> K<sup>\u22121</sup> and 4.18 MJ m<sup>\u22123</sup> K<sup>\u22121</sup>", "<b>Oke (1987)</b>, Table 2.1"),
        source_row("Porosity", "Sandy and clay 40%, peat 80%", "<b>Oke (1987)</b>, Table 2.1"),
        source_row("Heat capacity C", "Sum of the parts, without air", "<b>Oke (1987)</b>, p. 375; Topic 10, Slide 14"),
        source_row("Diffusivity &kappa; and admittance &mu;", "k / C and &radic;(k C)", "<b>Oke (1987)</b>, pp. 43 and 46; Topic 10, Slide 28; Topic 11, Slide 19"),
        source_row("k between dry and saturated, and at other porosities", "An equation that starts and ends at Oke\u2019s values. Oke shows the shape of the curve (Fig. 2.5a) but gives no equation.", "C\u00f4t\u00e9 and Konrad (2005). It fits the measurements in Ochsner et al. (2001), Fig. 2, better than the de Vries (1963) model."),
        source_row("Mineral soil", "55% porosity, with minerals halfway between Oke\u2019s sandy and clay soils", "Topic 10, Slide 16, for the porosity. Halfway is a choice made for this app.")
      ),
      help("Real soils can differ from all of these values."),
      tags$p(class = "help-text", HTML(paste0("More to read: ", chapter, "."))),
      tags$h4(class = "small-title", "References"),
      tags$p(class = "help-text", HTML("C\u00f4t\u00e9, J. and J.-M. Konrad. 2005. A generalized thermal conductivity model for soils and construction materials. <i>Canadian Geotechnical Journal</i> 42, 443\u2013458.<br>de Vries, D.A. 1963. Thermal properties of soils. In W.R. van Wijk (ed.), <i>Physics of Plant Environment</i>, 210\u2013235.<br>Ochsner, T.E., R. Horton and T. Ren. 2001. A new perspective on soil thermal properties. <i>Soil Science Society of America Journal</i> 65, 1641\u20131647.<br>Oke, T.R. 1987. <i>Boundary Layer Climates</i>, 2nd ed.")))
  )
)

depth_input <- function(p, value, step) {
  d <- periods[[p]]
  conditionalPanel(sprintf("input.period == '%s'", p),
    sliderInput(paste0("z_", p), sprintf("Depth (%s)", d$depth_unit), 0, d$zmax, value, step = step, ticks = FALSE))
}
supply_input <- function(p, max, value, step) {
  conditionalPanel(sprintf("input.period == '%s'", p),
    sliderInput(paste0("H_", p), HTML("Heat supply, amplitude (W m<sup>\u22122</sup>)"), 0, max, value, step = step, ticks = FALSE))
}

wave_tab <- nav_panel(
  "Temperature waves", value = "waves",
  tags$p("The sun warms and cools the surface in a regular cycle. The cycle moves down into the soil as a wave. The deeper it goes, the smaller and later it gets."),
  card(card_body(
    layout_columns(
      col_widths = breakpoints(sm = 12, md = c(6, 6), xl = c(3, 3, 3, 3)),
      radioButtons("period", "Length of the cycle",
                   c("One day" = "day", "One year" = "year", "15 minutes (passing clouds)" = "cloud")),
      div(depth_input("day", 10, 1), depth_input("year", 2, 0.1), depth_input("cloud", 1, 0.1),
          sliderInput("mean", "Mean surface temperature (\u00b0C)", -10, 30, 15, step = 1, ticks = FALSE)),
      radioButtons("forcing", "What stays the same?",
                   choiceNames = list("The surface temperature", HTML("The heat supply (Q* \u2212 Q<sub>E</sub>)")),
                   choiceValues = c("temperature", "heat")),
      div(
        conditionalPanel("input.forcing == 'temperature'",
          sliderInput("amplitude", "Amplitude of the surface wave (K)", 0, 20, 10, step = 1, ticks = FALSE)),
        conditionalPanel("input.forcing == 'heat'",
          supply_input("day", 500, 300, 10), supply_input("year", 60, 30, 1), supply_input("cloud", 500, 300, 10),
          sliderInput("mu_air", HTML("Admittance of the air &mu;<sub>a</sub>"), 1000, 10000, 5000, step = 500, ticks = FALSE)))
    ),
    conditionalPanel("input.forcing == 'heat'",
      help("The soil and the air share the heat supply. A soil with a low admittance takes less heat, but its surface temperature changes more. \u03bca is higher when it is windy."))
  )),
  uiOutput("wave_stats"),
  div(class = "gap"),
  card(card_body(padding = c("10px", "16px"), layout_columns(
    col_widths = c(9, 3),
    sliderInput("moment", "Move through the cycle (%)", 0, 100, 55, step = 1, width = "100%", ticks = FALSE),
    div(style = "padding-top: 26px;",
        actionButton("play", "Play", class = "btn-sm btn-outline-secondary", style = "width:100%"))))),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(7, 5)),
    graph("Temperature over time", "time_plot", "370px",
          checkboxInput("more_depths", "Show more depths", FALSE), "time_text",
          hover = hover_opts("time_hover"), click = "time_click"),
    graph(textOutput("profile_title", inline = TRUE), "profile_plot", "400px",
          "The shaded area shows the full range over the cycle. The line is the temperature at this moment.",
          "profile_text", hover = hover_opts("profile_hover"), click = "profile_click")
  ),
  layout_columns(
    col_widths = breakpoints(sm = 12, lg = c(7, 5)),
    graph("The wave moving down", "heat_map", "360px",
          "Colour is temperature. The black line follows the maximum: it slopes because deeper soil warms later. Click to choose a depth and time.",
          "map_text", hover = hover_opts("map_hover"), click = "map_click"),
    graph("Smaller and later with depth", "decay_plot", "390px",
          "Amplitude decreases exponentially. The time lag increases linearly.")
  ),
  accordion(
    open = FALSE,
    accordion_panel("Try this", try_this(
      list("Keep the daily cycle and compare the mineral soil with peat. Where does the wave go deeper?",
           "In the mineral soil. Its diffusivity \u03ba is higher, so its damping depth D is larger, and the wave arrives sooner at every depth."),
      list("Change from one day to one year. How many times deeper does the wave go?",
           "About 19 times, for any soil. D depends on the square root of the period, and \u221a365 \u2248 19."),
      list("Is there a depth where the soil is coolest when the surface is warmest?",
           "Yes, where the lag is half a cycle. That is at \u03c0 \u00d7 D. The wave is very small there, only about 4% of the surface amplitude."),
      list("Choose \u201cThe heat supply\u201d and compare a dry soil with the same soil saturated. Which surface has the larger temperature range?",
           "The dry one. Its admittance \u03bc is low, so it does not take up heat easily, and more of the heat goes to the air. This is one reason why dry surfaces have hot days and cold nights."),
      list("Move the water content from 0 to saturated and watch D. Does more water always make the wave go deeper?",
           "No. D follows \u03ba, which has a maximum in a moist soil. A very wet mineral soil has a smaller D than a moist one."),
      list("Real soils do not follow these curves exactly. What does this model leave out?",
           "Clouds and rain, freezing and melting, snow cover, and layers with different properties (Topic 12, Slide 32). It assumes one uniform soil and a perfect sine wave at the surface.")
    )),
    accordion_panel("Equations",
      eq("T(z, t) = T\u0304<sub>0</sub> + &Delta;T<sub>0</sub> e<sup>\u2212z/D</sup> sin(&omega;t \u2212 z/D)"),
      eq("&omega; = 2&pi; / P &nbsp; (angular frequency)"),
      eq("D = &radic;(2&kappa; / &omega;) &nbsp; (damping depth: the amplitude is 37% of the surface value)"),
      eq("&Delta;t<sub>m</sub> = (z<sub>2</sub> \u2212 z<sub>1</sub>) &radic;(1 / (2&omega;&kappa;)) &nbsp; (time lag)"),
      eq("&Delta;T<sub>0</sub> = &Delta;(Q* \u2212 Q<sub>E</sub>) / [(&mu;<sub>s</sub> + &mu;<sub>a</sub>) &radic;&omega;] &nbsp; (only for \u201cthe heat supply\u201d)"),
      help("The surface is warmest at 13:00 in the daily cycle and in mid-July in the annual cycle.")),
    accordion_panel("Sources",
      source_table(
        source_row("Temperature wave T(z, t)", "Solution for a uniform soil and a sine wave at the surface", "Topic 12, Slides 21 and 25"),
        source_row("Damping depth and amplitude", "D = &radic;(2&kappa; / &omega;)", "Topic 12, Slide 26; Oke (1987), Eq. 2.6"),
        source_row("Time lag", "&Delta;t<sub>m</sub>", "Topic 12, Slide 28; Oke (1987), Eq. 2.7"),
        source_row("Sharing heat between soil and air", "Q<sub>G</sub> / Q<sub>H</sub> = &mu;<sub>s</sub> / &mu;<sub>a</sub>", "Topic 11, Slide 29; Oke (1987), p. 46"),
        source_row("Surface amplitude for a given heat supply", "&Delta;T<sub>0</sub>, the last equation above", "Worked out for this app from the wave solution and heat sharing"),
        source_row("&kappa; and &mu; of the soil", "From the first tab", "See Sources on the first tab")
      ))
  )
)

ui <- page_navbar(
  title = "GEOG 321: Soil heat", id = "tab", fillable = FALSE, lang = "en",
  window_title = "GEOG 321: Soil heat",
  sidebar = controls,
  header = tags$head(tags$style(HTML(css))),
  properties_tab, wave_tab
)

# ---- 5. Server --------------------------------------------------------------

server <- function(input, output, session) {

  # -- The soil --
  observeEvent(input$soil, {
    s <- soils[soils$name == input$soil, ]
    if (nrow(s) == 1) for (id in c("porosity", "organic", "sand")) updateSliderInput(session, id, value = s[[id]])
  }, ignoreInit = TRUE)
  observeEvent(input$porosity, {
    P <- input$porosity / 100
    updateSliderInput(session, "theta", max = P, value = min(input$theta, P))
  })
  # If a slider no longer fits the soil in the menu, call it "My own mix"
  settled <- debounce(reactive(c(input$porosity, input$organic, input$sand)), 700)
  observeEvent(settled(), {
    s <- soils[soils$name == input$soil, ]
    if (nrow(s) == 1 && any(settled() != unlist(s[c("porosity", "organic", "sand")])))
      updateSelectInput(session, "soil", selected = MIX)
  }, ignoreInit = TRUE)

  soil <- reactive(list(porosity = input$porosity, organic = input$organic, sand = input$sand,
                        theta = min(input$theta, input$porosity / 100)))
  now <- reactive(properties(soil()))

  saved <- reactiveVal(NULL)
  observeEvent(input$save, {
    saved(soil())
    updateSelectInput(session, "compare", selected = "saved")
    showNotification("Saved. Now change the soil to compare.", duration = 4)
  })
  other_soil <- reactive({
    s <- soil()
    switch(input$compare,
      none = NULL, saved = saved(),
      dry = modifyList(s, list(theta = 0)),
      wet = modifyList(s, list(theta = s$porosity / 100)),
      { x <- as.list(soils[soils$name == input$compare, -1]); x$theta <- min(s$theta, x$porosity / 100); x })
  })
  other <- reactive(if (is.null(other_soil())) NULL else properties(other_soil()))
  other_name <- reactive(switch(input$compare, saved = "Saved soil", dry = "Same soil, dry",
                                wet = "Same soil, saturated", input$compare))
  soil_name <- reactive(if (input$soil == MIX) "My mix" else input$soil)

  stat <- function(name, big, unit = "", note = NULL, compare = NULL) {
    div(class = "stat", div(class = "name", HTML(name)),
        div(class = "big", HTML(big), span(class = "unit", HTML(unit))),
        if (!is.null(compare)) div(class = "other", HTML(paste0(other_name(), ": ", compare))),
        if (!is.null(note)) div(class = "note", HTML(note)))
  }

  # ---- Tab 1 ----
  output$property_stats <- renderUI({
    n <- now(); o <- other()
    vs <- function(f) if (is.null(o)) NULL else f(o)
    div(class = "stats", `aria-live` = "polite",
      stat("Heat capacity <i>C</i>", sig(n$C / 1e6), "MJ m<sup>\u22123</sup> K<sup>\u22121</sup>",
           "Heat needed to warm 1 m<sup>3</sup> by 1 K", vs(function(x) sig(x$C / 1e6))),
      stat("Thermal conductivity <i>k</i>", sig(n$k), "W m<sup>\u22121</sup> K<sup>\u22121</sup>",
           "How well heat moves through the soil", vs(function(x) sig(x$k))),
      stat("Thermal diffusivity <i>&kappa;</i> = <i>k</i> / <i>C</i>", sig(n$kappa * 1e6),
           "&times; 10<sup>\u22126</sup> m<sup>2</sup> s<sup>\u22121</sup>",
           "How fast a temperature wave moves down", vs(function(x) sig(x$kappa * 1e6))),
      stat("Thermal admittance <i>&mu;</i> = &radic;(<i>k C</i>)", num(n$mu, 0),
           "J m<sup>\u22122</sup> K<sup>\u22121</sup> s<sup>\u2212\u00bd</sup>",
           "How easily the surface takes up or releases heat", vs(function(x) num(x$mu, 0))))
  })

  output$mix_plot <- renderPlot({
    n <- now(); o <- other()
    plot_style(c(1.8, 0.2, 0.2, 0.2))
    plot(NA, xlim = c(0, 10), ylim = c(0, 1), axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
    bar <- function(p, x0, x1, labels) {
      v <- c(p$theta_m, p$theta_o, p$theta_w, p$theta_a)
      name <- c("Minerals", "Organic", "Water", "Air")
      top <- cumsum(v); low <- top - v
      rect(x0, low, x1, top, col = unlist(col[c("mineral", "organic", "water", "air")]), border = "white", lwd = 2)
      show <- v > 0.08
      if (labels) text((x0 + x1) / 2, ((top + low) / 2)[show], paste0(name, " ", num(v, 2))[show], cex = 0.88,
                       col = c(col$ink, "white", "white", col$ink)[show])
      rect(x0, 0, x1, 1, border = "#9aa3af")
    }
    if (is.null(o)) { bar(n, 0.1, 9.9, TRUE); axis(1, 5, soil_name(), tick = FALSE, line = -0.8, col.axis = col$ink) }
    else {
      bar(n, 0.1, 4.8, TRUE); bar(o, 5.2, 9.9, TRUE)
      axis(1, c(2.45, 7.55), c(soil_name(), other_name()), tick = FALSE, line = -0.8, col.axis = col$ink, gap.axis = -1)
    }
  }, res = 96, alt = reactive({ n <- now(); paste0("Volume fractions: minerals ", num(n$theta_m), ", organic matter ",
      num(n$theta_o), ", water ", num(n$theta_w), ", air ", num(n$theta_a), ".") }))

  output$grain_plot <- renderPlot({
    s <- soil(); S <- s$theta / (s$porosity / 100)
    organic <- sketch$place <= round(length(sketch$place) * s$organic / 100)
    colour <- ifelse(sketch$pore, ifelse(sketch$rank <= S, col$water, col$air),
                     ifelse(organic[sketch$grain], col$organic, col$mineral))
    par(mar = rep(0, 4))
    scale <- max(par("pin") / c(sketch$nx, sketch$ny))   # keeps the grains round
    plot(NA, xlim = c(0, par("pin")[1] / scale), ylim = c(0, par("pin")[2] / scale), axes = FALSE,
         xlab = "", ylab = "", xaxs = "i", yaxs = "i")
    rasterImage(as.raster(matrix(colour, sketch$ny, sketch$nx, byrow = TRUE)), 0, 0, sketch$nx, sketch$ny)
  }, res = 96, alt = "Sketch of soil grains. Water fills the narrow spaces where grains touch first, then the rest of the pores.")
  output$grain_text <- renderText({
    s <- soil(); S <- s$theta / (s$porosity / 100)
    paste0(round(100 * S), "% of the pore space is full of water. ",
      if (S == 0) "Heat can only cross at tiny contact points." else
      if (S < 0.35) "Water makes bridges where the grains touch." else
      if (S < 0.95 && s$organic > 50) "More water replaces air, so heat moves better." else
      if (S < 0.95) "The bridges are in place. More water adds less and less." else "The soil is saturated.")
  })

  # Values of the feature on the horizontal axis
  feature_range <- function(f, s) switch(f, theta = c(0, s$porosity / 100),
                                         porosity = c(max(30, ceiling(100 * s$theta)), 90), c(0, 100))
  along <- function(s, f) {
    r <- feature_range(f, s)
    x <- seq(r[1], r[2], length.out = 101)
    s[[f]] <- x
    list(x = x, p = properties(s))
  }
  # One graph for each property: name in properties(), scale, title, smallest top of the axis
  curve <- function(v, scale, title, floor_max, name) {
    output[[paste0("curve_", v)]] <- renderPlot({
      f <- input$feature; s <- soil(); a <- along(s, f)
      b <- if (is.null(other_soil())) NULL else along(other_soil(), f)
      xlim <- switch(f, theta = c(0, max(0.6, s$porosity / 100, other_soil()$porosity / 100)),
                     porosity = c(30, 90), c(0, 100))
      y <- rep_len(a$p[[v]] / scale, 101)
      y2 <- if (!is.null(b)) rep_len(b$p[[v]] / scale, 101)
      at <- pretty(c(0, max(y, y2, floor_max)), 4)
      plot_style(c(3.4, 3.3, 2.6, 0.8))
      plot(NA, xlim = xlim, ylim = range(at), axes = FALSE, xlab = "", ylab = "", xaxs = "i", yaxs = "i")
      abline(h = at, col = col$grid)
      if (!is.null(b)) lines(b$x, y2, lwd = 2.5, lty = 2, col = col$compare, xpd = NA)
      lines(a$x, y, lwd = 2.5, col = col$soil, xpd = NA)
      if (!is.null(b)) dot(other_soil()[[f]], other()[[v]] / scale, col$compare)
      dot(s[[f]], now()[[v]] / scale, col$soil)
      y_axis(at); x_axis()
      x_title(switch(f, theta = expression("Water content" ~ theta[w] ~ (m^3 ~ m^-3)), porosity = "Porosity (%)",
                     organic = "Organic matter (% of solids)", sand = "Minerals: clay (0) to sandy (100)"))
      mtext(title, 3, line = 1, adj = 0, at = grconvertX(0.02, "nfc", "user"), cex = 0.95)
    }, res = 96, alt = reactive(paste(name, "against", switch(input$feature, theta = "water content",
         porosity = "porosity", organic = "organic matter", "kind of minerals"), "for this soil.")))
    observeEvent(input[[paste0("click_", v)]], {
      f <- input$feature; r <- feature_range(f, soil())
      x <- min(r[2], max(r[1], input[[paste0("click_", v)]]$x))
      updateSliderInput(session, f, value = switch(f, theta = round(x, 2), porosity = round(x), 5 * round(x / 5)))
    })
  }
  curve("C", 1e6, expression(bold("Heat capacity") ~ C ~ (MJ ~ m^-3 ~ K^-1)), 1, "Heat capacity")
  curve("k", 1, expression(bold("Conductivity") ~ k ~ (W ~ m^-1 ~ K^-1)), 0.5, "Thermal conductivity")
  curve("kappa", 1e-6, expression(bold("Diffusivity") ~ kappa ~ (10^-6 ~ m^2 ~ s^-1)), 0.2, "Thermal diffusivity")
  curve("mu", 1, expression(bold("Admittance") ~ mu ~ (J ~ m^-2 ~ K^-1 ~ s^{-1/2})), 500, "Thermal admittance")

  output$curve_text <- renderText(paste0("Solid line: ", soil_name(), ".",
    if (!is.null(other_soil())) paste0(" Dashed line: ", other_name(), "."),
    switch(input$feature,
      theta = " The line ends where all the pores are full.",
      porosity = if (soil()$theta > 0.3) " The line starts where all the pores are full." else "",
      organic = "", sand = if (soil()$organic == 100) " This soil has no minerals, so this has no effect." else
        " Sandy minerals raise k and lower C a little.")))

  # ---- Tab 2 ----
  cycle <- reactive(c(list(id = input$period), periods[[input$period]]))
  z_now <- reactive(input[[paste0("z_", input$period)]])         # cm or m
  t_now <- reactive(input$moment / 100 * cycle()$P)              # s
  # Everything about the wave in one soil
  wave_in <- function(p) {
    if (is.null(p)) return(NULL)
    y <- cycle(); omega <- angular_frequency(y$P)
    A <- if (input$forcing == "heat") shared_amplitude(input[[paste0("H_", y$id)]], p$mu, input$mu_air, omega) else input$amplitude
    list(D = damping_depth(p$kappa, omega), A = A, share = p$mu / (p$mu + input$mu_air),
         amp = function(z) A * exp(-z * y$unit / damping_depth(p$kappa, omega)),
         lag = function(z) time_lag(z * y$unit, p$kappa, omega),
         T = function(z, t) wave(z * y$unit, t, input$mean, A, p$kappa, y$P, y$peak))
  }
  here  <- reactive(wave_in(now()))
  there <- reactive(wave_in(other()))

  show_depth <- function(m) if (m >= 1) paste(num(m, 1), "m") else if (m < 0.1) paste(num(100 * m, 1), "cm") else paste(num(100 * m, 0), "cm")
  z_label <- reactive(paste(z_now(), cycle()$depth_unit))
  output$wave_stats <- renderUI({
    a <- here(); b <- there(); z <- z_now(); y <- cycle()
    vs <- function(f) if (is.null(b)) NULL else f(b)
    div(class = "stats six", `aria-live` = "polite",
      stat("Damping depth <i>D</i>", show_depth(a$D), "", "Amplitude is 37% of the surface value", vs(function(x) show_depth(x$D))),
      stat("The wave almost disappears at", show_depth(4.6 * a$D), "", "4.6 <i>D</i>, where 1% is left", vs(function(x) show_depth(4.6 * x$D))),
      stat("Surface amplitude &Delta;T<sub>0</sub>", num(a$A, 1), "K",
           if (input$forcing == "heat") paste0("The soil takes ", round(100 * a$share), "% of the heat",
             if (!is.null(b)) paste0(" (", other_name(), ": ", round(100 * b$share), "%)")) else "Half of the range from minimum to maximum",
           vs(function(x) paste(num(x$A, 1), "K"))),
      stat(paste("Amplitude at", z_label()), num(a$amp(z), 2), "K",
           paste0(num(100 * exp(-z * y$unit / a$D), 0), "% of the surface amplitude"), vs(function(x) paste(num(x$amp(z), 2), "K"))),
      stat(paste("Time lag at", z_label()), show_lag(a$lag(z)), "", "After the surface", vs(function(x) show_lag(x$lag(z)))),
      stat(paste("Warmest at", z_label()), show_when(y$peak + a$lag(z), y$id), "",
           paste0("The surface is warmest ", if (y$id == "year") "on " else "at ", show_when(y$peak, y$id),
                  if (a$lag(z) + y$peak >= y$P) ". This maximum is in a later cycle." else ""),
           vs(function(x) show_when(y$peak + x$lag(z), y$id))))
  })

  # Passing clouds change the surface temperature much less than day and night do
  observeEvent(input$period, updateSliderInput(session, "amplitude", value = if (input$period == "cloud") 2 else 10),
               ignoreInit = TRUE)

  # Play through the cycle
  playing <- reactiveVal(FALSE)
  observeEvent(input$play, playing(!playing()))
  observe(updateActionButton(session, "play", label = if (playing()) "Stop" else "Play"))
  observeEvent(input$tab, playing(FALSE))
  observe({
    req(playing()); invalidateLater(450, session)
    isolate(updateSliderInput(session, "moment", value = (input$moment + 4) %% 100))
  })
  go_to_time  <- function(x) updateSliderInput(session, "moment", value = min(100, max(0, round(100 * x / cycle()$tmax))))
  go_to_depth <- function(z) {
    y <- cycle()
    updateSliderInput(session, paste0("z_", y$id), value = min(y$zmax, max(0, round(z, if (y$id == "day") 0 else 1))))
  }

  time_axis <- function(y) {
    if (y$id == "day") { at <- seq(0, 24, 6); x_axis(at = at, labels = sprintf("%02d:00", at)); x_title("Time of day") }
    else if (y$id == "year") {
      ends <- c(0, cumsum(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31)))
      x_axis(at = ends, labels = FALSE)
      axis(1, at = (head(ends, -1) + tail(ends, -1)) / 2, labels = substr(month.abb, 1, if (par("pin")[1] < 4.6) 1 else 3),
           tick = FALSE, line = -0.4, gap.axis = 0.1)
    } else { x_axis(at = seq(0, 15, 3)); x_title("Time (minutes)") }
  }
  # The largest wave of the two soils sets the temperature axis
  temp_limits <- reactive({
    A <- max(here()$A, there()$A, 1); input$mean + c(-1, 1) * A * 1.05
  })
  depth_name <- function(z, y) if (z == 0) "Surface" else paste(z, y$depth_unit)

  output$time_plot <- renderPlot({
    y <- cycle(); a <- here(); b <- there(); z <- z_now()
    x <- seq(0, y$tmax, length.out = 241); t <- x * y$time_unit
    plot_style(c(3.4, 4.2, 2, 1)); lim <- temp_limits()
    plot(NA, xlim = c(0, y$tmax), ylim = lim, axes = FALSE, xaxs = "i", yaxs = "i", xlab = "", ylab = "Temperature (\u00b0C)")
    at <- pretty(lim, 6); at <- at[at >= lim[1] & at <= lim[2]]
    abline(h = at, col = col$grid); abline(h = input$mean, col = "#9aa3af", lty = 3)
    abline(v = t_now() / y$time_unit, col = "#9aa3af")
    surface <- a$T(0, t)
    if (isTRUE(input$more_depths)) {
      lines(x, surface, lwd = 2, col = col$ink)
      for (i in 4:1) lines(x, a$T(y$depths[i], t), lwd = 2.2, col = depth_colours[i])
      legend_top(c("Surface", paste(y$depths, y$depth_unit)), c(col$ink, depth_colours))
    } else {
      if (!is.null(b)) {
        if (input$forcing == "heat") lines(x, b$T(0, t), lwd = 1.6, lty = 2, col = col$ink)
        lines(x, b$T(z, t), lwd = 2.5, lty = 2, col = col$compare)
      }
      lines(x, surface, lwd = 2, col = col$ink)
      lines(x, a$T(z, t), lwd = 3, col = col$soil)
      # Mark the maximum at the surface and at depth
      top <- (y$peak + a$lag(z)) %% y$P
      dot(y$peak / y$time_unit, input$mean + a$A, col$ink)
      dot(top / y$time_unit, input$mean + a$amp(z), col$soil)
      legend_top(c("Surface", z_label(), if (!is.null(b)) paste0(z_label(), ", ", tolower(other_name()))),
                 c(col$ink, col$soil, if (!is.null(b)) col$compare), lty = c(1, 1, if (!is.null(b)) 2))
    }
    y_axis(at); time_axis(y)
  }, res = 96, alt = reactive(paste0("Temperature over one cycle at the surface and at ", z_label(), ". The amplitude is ",
      num(here()$A, 1), " K at the surface and ", num(here()$amp(z_now()), 2), " K at depth.")))
  output$time_text <- renderText({
    h <- input$time_hover; y <- cycle(); a <- here(); b <- there()
    t <- if (is.null(h)) t_now() else h$x * y$time_unit
    paste0(show_when(min(t, y$P - 1), y$id), ": surface ", temp(a$T(0, t)), ", ", z_label(), " ", temp(a$T(z_now(), t)),
           if (!is.null(b)) paste0(" (", other_name(), ": ", temp(b$T(z_now(), t)), ")"),
           if (!is.null(b) && input$forcing == "heat" && !isTRUE(input$more_depths))
             paste0(". Thin dashed line: the surface (", other_name(), ")."))
  })
  observeEvent(input$time_click, go_to_time(input$time_click$x))

  output$profile_title <- renderText(paste("Temperature with depth:", show_when(min(t_now(), cycle()$P - 1), input$period)))
  depth_axis <- function(y) y_axis(pretty(c(0, y$zmax), 6))
  output$profile_plot <- renderPlot({
    y <- cycle(); a <- here(); b <- there(); z <- seq(0, y$zmax, length.out = 121); lim <- temp_limits()
    plot_style(c(3.4, 4.2, 2, 1))
    plot(NA, xlim = lim, ylim = c(y$zmax, 0), axes = FALSE, xaxs = "i", yaxs = "i", xlab = "", ylab = paste0("Depth (", y$depth_unit, ")"))
    polygon(c(input$mean - a$amp(z), rev(input$mean + a$amp(z))), c(z, rev(z)), col = "#f8e3d1", border = NA)
    if (!is.null(b)) for (s in c(-1, 1)) lines(input$mean + s * b$amp(z), z, lty = 2, lwd = 1.3, col = col$compare)
    abline(h = z_now(), col = "#9aa3af"); abline(v = input$mean, lty = 3, col = "#9aa3af")
    D <- a$D / y$unit
    if (D < y$zmax && a$A > 0) {
      w <- a$A * exp(-1)
      arrows(input$mean - w, D, input$mean + w, D, code = 3, length = 0.06, col = col$soil, lwd = 1.6)
      text(input$mean + w, D, "D: 37%", pos = 4, cex = 0.88, col = col$ink)
    }
    if (!is.null(b)) lines(b$T(z, t_now()), z, lwd = 2.5, lty = 2, col = col$compare)
    lines(a$T(z, t_now()), z, lwd = 3, col = col$soil)
    segments(lim[1], 0, lim[2], 0, col = col$ink, lwd = 2, xpd = NA)
    dot(a$T(z_now(), t_now()), z_now(), col$soil)
    depth_axis(y); x_axis(); x_title("Temperature (\u00b0C)")
    legend_top(c(soil_name(), if (!is.null(b)) other_name()), c(col$soil, if (!is.null(b)) col$compare), lty = c(1, if (!is.null(b)) 2))
  }, res = 96, alt = reactive(paste0("Soil temperature against depth, with the range over the cycle. The range narrows with depth. The damping depth is ",
      show_depth(here()$D), ".")))
  output$profile_text <- renderText({
    h <- input$profile_hover; y <- cycle(); a <- here(); b <- there()
    z <- if (is.null(h)) z_now() else round(min(y$zmax, max(0, h$y)), if (y$id == "day") 0 else 1)
    flux <- -now()$k * (a$T(1e-4, t_now()) - a$T(0, t_now())) / (1e-4 * y$unit)
    paste0(depth_name(z, y), ": ", temp(a$T(z, t_now())), if (!is.null(b)) paste0(" (", other_name(), ": ", temp(b$T(z, t_now())), ")"),
           ". Heat flux at the surface: ", num(flux, 0), " W m\u207b\u00b2",
           if (round(flux) > 0) ", down into the soil." else if (round(flux) < 0) ", up to the surface." else ".")
  })
  observeEvent(input$profile_click, go_to_depth(input$profile_click$y))

  output$heat_map <- renderPlot({
    y <- cycle(); a <- here(); b <- there()
    x <- seq(0, y$tmax, length.out = 121); z <- seq(0, y$zmax, length.out = 91)
    v <- outer(x, z, function(x, z) a$T(z, x * y$time_unit))
    A <- max(a$A, 0.01)
    plot_style(c(3.4, 4.2, 2.6, 1))
    plot(NA, xlim = c(0, y$tmax), ylim = c(y$zmax, 0), axes = FALSE, xaxs = "i", yaxs = "i", xlab = "", ylab = paste0("Depth (", y$depth_unit, ")"))
    image(x, z, v, zlim = input$mean + c(-1.001, 1.001) * A, col = heat_colours, add = TRUE, useRaster = TRUE)
    # The line that follows the maximum, for as many cycles as fit in the graph
    ridge <- function(w, colour, lty) {
      end <- min(y$zmax, 4.6 * w$D / y$unit)
      for (i in -3:0) {
        t <- (y$peak + i * y$P + w$lag(c(0, end))) / y$time_unit
        clip(0, y$tmax, y$zmax, 0); lines(t, c(0, end), lwd = 2.5, lty = lty, col = colour)
      }
      do.call(clip, as.list(par("usr")[c(1, 2, 3, 4)]))
    }
    ridge(a, col$ink, 1)
    if (!is.null(b)) ridge(b, col$compare, 2)
    abline(v = t_now() / y$time_unit, h = z_now(), col = "#6b7280a0")
    points(t_now() / y$time_unit, z_now(), pch = 21, bg = "white", col = col$ink, cex = 1.7, lwd = 2, xpd = NA)
    depth_axis(y); time_axis(y)
    # Colour scale
    u <- par("usr"); w <- diff(u[1:2]); h <- u[3] - u[4]
    bx <- seq(u[2] - 0.4 * w, u[2], length.out = 121); by <- -h * c(0.035, 0.075)
    rect(bx[-121], by[1], bx[-1], by[2], col = heat_colours, border = NA, xpd = NA)
    text(bx[c(1, 61, 121)], by[2], num(input$mean + c(-1, 0, 1) * a$A, 1), pos = 3, offset = 0.2, cex = 0.8, col = col$muted, xpd = NA)
    text(bx[1], mean(by), "Temperature (\u00b0C)", pos = 2, cex = 0.85, xpd = NA)
  }, res = 96, alt = "Map of soil temperature by time and depth. The warm part of the wave reaches deeper soil later and fades with depth.")
  output$map_text <- renderText({
    h <- input$map_hover; y <- cycle()
    if (is.null(h)) return(paste0("This map is for the soil on the left (", soil_name(), ").",
      if (!is.null(there())) paste0(" Dashed line: the maximum in the other soil (", other_name(), ").")))
    z <- round(min(y$zmax, max(0, h$y)), if (y$id == "day") 0 else 1)
    paste0(depth_name(z, y), ", ", show_when(min(h$x * y$time_unit, y$P - 1), y$id), ": ", temp(here()$T(z, h$x * y$time_unit)))
  })
  observeEvent(input$map_click, { go_to_time(input$map_click$x); go_to_depth(input$map_click$y) })

  output$decay_plot <- renderPlot({
    y <- cycle(); a <- here(); b <- there(); z <- seq(0, y$zmax, length.out = 121)
    lag_unit <- switch(y$id, day = 3600, year = 86400 * 365.25 / 12, cloud = 60)
    lag_label <- switch(y$id, day = "Time lag (hours)", year = "Time lag (months)", cloud = "Time lag (min)")
    plot_style(); par(mfrow = c(1, 2), cex = 1)
    panel <- function(f, label, mar, ylab) {
      par(mar = mar)
      at <- pretty(c(0, f(a)(c(0, y$zmax)), if (!is.null(b)) f(b)(c(0, y$zmax))), 4)
      if (max(at) <= 0 || min(at) < 0) at <- c(0, 1)
      plot(NA, xlim = range(at), ylim = c(y$zmax, 0), axes = FALSE, xaxs = "i", yaxs = "i", xlab = "", ylab = ylab)
      abline(v = at, col = col$grid); abline(h = z_now(), col = "#9aa3af")
      if (!is.null(b)) { lines(f(b)(z), z, lwd = 2.5, lty = 2, col = col$compare, xpd = NA); dot(f(b)(z_now()), z_now(), col$compare) }
      lines(f(a)(z), z, lwd = 3, col = col$soil, xpd = NA); dot(f(a)(z_now()), z_now(), col$soil)
      x_axis(at = at); depth_axis(y); x_title(label)
    }
    panel(function(w) w$amp, "Amplitude (K)", c(3.4, 4, 1, 0.8), paste0("Depth (", y$depth_unit, ")"))
    panel(function(w) function(z) w$lag(z) / lag_unit, lag_label, c(3.4, 2.4, 1, 1.4), "")
  }, res = 96, alt = "Two graphs against depth. Amplitude decreases exponentially and time lag increases in a straight line.")
}

shinyApp(ui, server)
