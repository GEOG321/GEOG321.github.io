# =============================================================================
# R tutorial: solutions to the YOUR TURN exercises
# GEOG 321 - Climatic Environments, McGill University
# =============================================================================
#
# Try each exercise yourself before you look here. There is often more than one
# way to write the code. If your result matches the "Check", your way works too.
#
# Run this script from the top. It doesn't need anything from the tutorial.

library(lubridate)

# Show decimal hours as hours:minutes:seconds (tutorial, Section 6)
show_time <- function(hours) format(hms::as_hms(round(hours * 3600)))


# Your turn 1 ------------------------------------------------------------
# Write each calculation in R.

# (a) 12 plus 18, all divided by 5                              Check: 6
turn1a <- (12 + 18) / 5
turn1a

# (b) 60 divided by the product of 4 and 5                      Check: 3
turn1b <- 60 / (4 * 5)
turn1b

# (c) 81 to the power 1/4                                       Check: 3
turn1c <- 81^(1/4)
turn1c

# (d) 4 x 10^-3 times 5 x 10^5                                  Check: 2000
turn1d <- 4e-3 * 5e5
turn1d


# Your turn 2 ------------------------------------------------------------
# A lake has an albedo of 0.08 and receives 650 W m-2 of short-wave radiation.
K_down_lake <- 650     # in W m-2
albedo_lake <- 0.08    # no units

# (a) How much is reflected?                                    Check: 52
K_up_lake <- albedo_lake * K_down_lake
K_up_lake              # in W m-2

# (b) How much is absorbed? Use the names, not the numbers.     Check: 598
K_absorbed_lake <- K_down_lake - K_up_lake
K_absorbed_lake        # in W m-2

# (c) Change albedo_lake to 0.60, for a frozen lake. Run everything from that
#     line down again. How does the absorbed radiation change?  Check: 260
#     It drops from 598 to 260 W m-2, because ice reflects much more sunlight.


# Your turn 3 ------------------------------------------------------------
# (a) Convert 450 g to kg.                                      Check: 0.45
mass_kg <- 450 / 1000
mass_kg

# (b) A temperature changes by 3 K per cm. Convert this to K per m.
#     Should the number get larger or smaller?                  Check: 300
change_per_m <- 3 * 100
change_per_m

# (c) A snowpack is 60 cm deep on day 10 and 45 cm deep on day 16.
#     Find the rate of change, in cm per day.                   Check: -2.5
snow_rate <- (45 - 60) / (16 - 10)
snow_rate
#     What does the minus sign mean?
#     The snowpack is getting shallower. It loses 2.5 cm per day.


# Your turn 4 ------------------------------------------------------------
# (a) Find the cosine of 60 degrees.                            Check: 0.5
cos_60 <- cos(60 * pi / 180)
cos_60

# (b) A flagpole is 10 m tall and the sun is 40 degrees above the horizon.
#     Shadow length = height / tan(solar altitude). Find it.    Check: 11.9
pole_height  <- 10     # in m
sun_altitude <- 40     # in degrees
shadow <- pole_height / tan(sun_altitude * pi / 180)
round(shadow, 1)       # in m

# (c) Later, the shadow is 25 m long. The tangent of the solar altitude is now
#     10 / 25. Find the solar altitude, in degrees.             Check: 21.8
altitude_later <- atan(10 / 25) * 180 / pi
round(altitude_later, 1)


# Your turn 5 ------------------------------------------------------------
# A valley is part forest, part grass and part snow. Each surface covers a
# fraction of the area and has its own albedo.
fraction <- c(0.5, 0.3, 0.2)          # forest, grass, snow
albedos  <- c(0.15, 0.25, 0.80)       # forest, grass, snow

# (a) Check that the fractions add up to 1.                     Check: 1
fraction_total <- sum(fraction)
fraction_total

# (b) Multiply each albedo by its fraction, all in one line.
#                                               Check: 0.075 0.075 0.160
contribution <- fraction * albedos
contribution

# (c) Add these up to get the albedo of the whole valley.       Check: 0.31
valley_albedo <- sum(contribution)
valley_albedo

# (d) Select the albedo of snow by its position.                Check: 0.8
snow_albedo <- albedos[3]
snow_albedo


# Your turn 6 ------------------------------------------------------------
# (a) Find the day of year of March 1, 2027.                    Check: 60
doy_march1 <- yday(as.Date("2027-03-01"))
doy_march1

# (b) The sun rises at 06:48 and sets at 17:24. Write both times as decimal
#     hours, then find the length of the day.                   Check: 10.6
sunrise <- 6 + 48/60
sunset  <- 17 + 24/60
day_length <- sunset - sunrise
day_length             # in hours

# (c) It is 14:00. A storm is 45 km away and moves towards you at 10 m s-1.
#     When does it arrive?
#     Hint: work in metres and seconds, then convert to hours.  Check: 15:15:00
travel_time <- 45 * 1000 / 10
arrival     <- 14 + travel_time / 3600
travel_time            # in s
show_time(arrival)


# Your turn 7 ------------------------------------------------------------
# Two days of measurements at a weather station:
station <- data.frame(
  day      = c("Monday", "Tuesday"),
  temp_max = c(8.4, 5.1),                # in degrees C
  temp_min = c(-1.6, -3.9)               # in degrees C
)

# (a) Add a column with the daily temperature range (maximum minus minimum).
#                                                               Check: 10 9
station$range <- station$temp_max - station$temp_min
station

# (b) Find the average of the two maximum temperatures.         Check: 6.75
mean_max <- mean(station$temp_max)
mean_max


# Your turn 8 ------------------------------------------------------------
# (a) Write a function that converts km h-1 to m s-1. Divide by 3.6.
#     Replace NA after function(kmh).
to_ms <- function(kmh) kmh / 3.6
to_ms(36)              #                                        Check: 10
to_ms(c(18, 72))       #                                        Check: 5 20

# (b) Use to_ms() to convert a wind gust of 90 km h-1.          Check: 25
gust <- to_ms(90)
gust                   # in m s-1


# Your turn 9 ------------------------------------------------------------
# (a) A field absorbs 450 W m-2 out of an incoming 600 W m-2.
#     The equation is  K_abs = K_in * (1 - alpha).
#     Rearrange it to find the albedo, alpha.                   Check: 0.25
K_abs <- 450           # in W m-2
K_in  <- 600           # in W m-2
alpha <- 1 - K_abs / K_in
alpha

# (b) Put alpha back into the equation. Do you get 450?         Check: 450
K_abs_check <- K_in * (1 - alpha)
K_abs_check

# (c) The power P of a wind turbine depends on the wind speed u:  P = b * u^3
#     Rearrange it to find u, for P = 4000 W and b = 32.        Check: 5
P_turbine <- 4000      # in W
b         <- 32        # in W per (m s-1)^3
u_turbine <- (P_turbine / b)^(1/3)
u_turbine              # in m s-1


# Your turn 10 ------------------------------------------------------------
# Now the same field at night. There is no short-wave radiation. The field
# receives 280 W m-2 of long-wave radiation, and its surface is at 5 degrees C.
# Calculate the net radiation.                                  Check: -59
#
# This time there are no blanks. Give your night variables new names, such as
# Q_net_night, so that you don't overwrite the daytime results.

# PLAN (write your steps here as comments)
#     1. Write down what we know. Short-wave radiation is zero.
#     2. Convert the surface temperature to kelvin.
#     3. Subtract the emitted long-wave radiation from the incoming.

# CODE
L_down_night    <- 280        # in W m-2
surface_C_night <- 5          # in degrees C
sigma           <- 5.67e-8    # in W m-2 K-4

surface_K_night <- surface_C_night + 273.15

Q_net_night <- L_down_night - sigma * surface_K_night^4
round(Q_net_night)            # in W m-2

# CHECK (is the sign what you expect at night?)
#     Yes. It is negative, so the surface loses energy and cools down.


# Your turn 11 ------------------------------------------------------------
# This code runs without an error, but the result is wrong. A pond is 40 cm deep
# and covers 200 square metres. Its volume should be 80 cubic metres.
# Find the mistake and fix it.                                  Check: 80
pond_depth  <- 40 / 100      # depth of the pond
pond_area   <- 200     # in m2
pond_volume <- pond_depth * pond_area
pond_volume            # in m3
#     The depth was in cm. It has to be in m before we multiply.
