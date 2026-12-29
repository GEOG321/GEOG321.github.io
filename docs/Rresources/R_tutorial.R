# =============================================================================
# R tutorial: getting ready for the study questions
# GEOG 321 - Climatic Environments, McGill University
# =============================================================================
#
# This script builds on the R Basics page on the course website:
#   https://geog321.github.io/Rresources/RBasics.html
# It practises the R skills you need for the study questions. You don't need
# any R experience. The examples use made-up numbers, not the study questions.
#
# BEFORE YOU START
#   Install R, RStudio and the packages. The steps are on the website, under
#   R Resources > Running R on Your Own Computer.
#
# HOW TO USE THIS SCRIPT
#   1. Save it in your GEOG321 folder and open it in RStudio.
#   2. Click on a line of code and press Ctrl + Enter (Cmd + Enter on a Mac).
#      R runs that line, and the cursor moves to the next one.
#   3. Look at the result in the Console, the panel below this one.
#   4. Before you run a line, try to predict what it will give.
#   5. At each YOUR TURN, replace NA with your own code. Run your line, then
#      run the line below it to see the result. Compare it with the "Check".
#   6. Save often (Ctrl + S, or Cmd + S on a Mac).
#
#   Lines that start with # are comments. R ignores them.
#   To jump between sections, use the menu at the bottom left of this panel.
#
# WHERE YOU WILL USE EACH SECTION
#   Section                              Study questions
#   1  R as a calculator                 All topics
#   2  Variables                         All topics
#   3  Units                             Topics 10, 11, 12, 21 and 22
#   4  Functions and angles              Topics 4 and 5
#   5  Vectors                           Topics 4 and 18
#   6  Dates and times                   Topics 4, 5 and 12
#   7  Data frames                       Topics 4 and 18
#   8  Writing your own functions        Topics 4 and 5
#   9  Rearranging equations             Topics 5, 10, 11, 12 and 22
#   10 Plan, code, check                 All topics from Topic 5 on
#   11 Error messages                    All topics
#   12 From this script to the study question files
#
#   Short on time before Topic 4? Start with Sections 1, 2, 4, 5 and 6.


# 1. R as a calculator --------------------------------------------------------

3 + 7
3 * 7
10 / 4
2^3          # ^ means "to the power of"

# R multiplies and divides before it adds and subtracts.
# Use parentheses to change the order. These two lines give different results:
20 + 10 / 2
(20 + 10) / 2

# Everything below a fraction line needs parentheses too:
100 / 5 * 2      # this is (100 / 5) * 2
100 / (5 * 2)    # this is 100 divided by 10

# A fraction in an exponent also needs parentheses:
16^1/2           # this is (16^1) / 2
16^(1/2)         # this is the square root of 16

# A negative number needs parentheses before you square it:
-3^2             # this is -(3^2)
(-3)^2

# Always write the multiplication sign. R doesn't understand 2(3 + 4).
2 * (3 + 4)

# Very large and very small numbers use "e", which means "times 10 to the ...":
2.5e6            # 2.5 x 10^6
3e-4             # 3 x 10^-4
2.5e6 * 3e-4

# YOUR TURN 1
# Write each calculation in R.

# (a) 12 plus 18, all divided by 5                              Check: 6
turn1a <- NA   # replace NA
turn1a

# (b) 60 divided by the product of 4 and 5                      Check: 3
turn1b <- NA   # replace NA
turn1b

# (c) 81 to the power 1/4                                       Check: 3
turn1c <- NA   # replace NA
turn1c

# (d) 4 x 10^-3 times 5 x 10^5                                  Check: 2000
turn1d <- NA   # replace NA
turn1d


# 2. Variables ----------------------------------------------------------------

# A variable stores a value under a name. The arrow <- means "store as".
# Read this line as "wind_speed gets 4.2":
wind_speed <- 4.2     # in m s-1

# R stores the value without showing it. To see it, run its name:
wind_speed

# You can now calculate with the name:
wind_speed * 2

# That did not change the variable. To change it, store a new value:
wind_speed <- 6
wind_speed

# Good habits for the study questions:
#   - Give every known value a name, with its units in a comment.
#   - Choose names that say what the value is: air_temp, not x1.
#   - Use _ instead of a space. Names can't start with a number.
#   - Avoid the names T, c and pi. They already mean something in R.

# Here is an example. How much sunlight does a snow surface reflect?
K_down <- 500      # incoming short-wave radiation, in W m-2
albedo <- 0.80     # fraction reflected, no units

K_up <- albedo * K_down
K_up               # in W m-2

# R does NOT update results by itself. Change the albedo, then look at K_up:
albedo <- 0.20
K_up               # still the old result

# To update K_up, run its calculation again:
K_up <- albedo * K_down
K_up

# Capital letters matter. K_up and k_up are two different names.

# YOUR TURN 2
# A lake has an albedo of 0.08 and receives 650 W m-2 of short-wave radiation.
K_down_lake <- 650     # in W m-2
albedo_lake <- 0.08    # no units

# (a) How much is reflected?                                    Check: 52
K_up_lake <- NA   # replace NA
K_up_lake              # in W m-2

# (b) How much is absorbed? Use the names, not the numbers.     Check: 598
K_absorbed_lake <- NA   # replace NA
K_absorbed_lake        # in W m-2

# (c) Change albedo_lake to 0.60, for a frozen lake. Run everything from that
#     line down again. How does the absorbed radiation change?  Check: 260


# 3. Units --------------------------------------------------------------------

# R only sees numbers. It can't warn you when units don't match, so convert
# everything to base units first: m, kg, s, J, W and K.

# Prefixes:
#   k (kilo)  = 1e3       c (centi) = 1e-2      m (milli) = 1e-3
#   M (mega)  = 1e6       u (micro) = 1e-6 (we type u for the Greek letter mu)

depth_cm <- 25
depth_m  <- depth_cm / 100
depth_m

energy_kJ <- 3.6
energy_J  <- energy_kJ * 1e3
energy_J

hours_open <- 1.5
seconds    <- hours_open * 60 * 60
seconds

# Careful with "per" units. Example: temperature drops by 6 K per km.
# One metre is a much smaller step than one km, so the drop per metre is smaller:
drop_per_km <- 6                     # in K km-1
drop_per_m  <- drop_per_km / 1000    # in K m-1
drop_per_m

# A useful one: 1 W is 1 J per second. A surface receives 8.64 MJ m-2 in a day.
# What is that in W m-2, on average?
daily_total <- 8.64e6                # in J m-2
seconds_per_day <- 24 * 60 * 60
daily_total / seconds_per_day        # in W m-2

# A rate of change is a difference divided by a difference. Subtract in the
# same order above and below the line: always "second minus first".
# Example: a river rises from 1.20 m at 08:00 to 1.50 m at 14:00.
level_change <- 1.50 - 1.20          # in m
time_change  <- 14 - 8               # in hours
level_change / time_change           # in m per hour. Positive: it is rising.

# YOUR TURN 3
# (a) Convert 450 g to kg.                                      Check: 0.45
mass_kg <- NA   # replace NA
mass_kg

# (b) A temperature changes by 3 K per cm. Convert this to K per m.
#     Should the number get larger or smaller?                  Check: 300
change_per_m <- NA   # replace NA
change_per_m

# (c) A snowpack is 60 cm deep on day 10 and 45 cm deep on day 16.
#     Find the rate of change, in cm per day.                   Check: -2.5
snow_rate <- NA   # replace NA
snow_rate
#     What does the minus sign mean?


# 4. Functions and angles -----------------------------------------------------

# A function has a name and parentheses. What goes inside the parentheses is
# its input.
sqrt(49)               # square root
abs(-12)               # absolute value (drops the minus sign)
exp(1)                 # e to the power 1
log(10)                # the NATURAL logarithm (ln)
log10(1000)            # the base-10 logarithm

# Some functions take more than one input, separated by commas:
round(3.14159, 2)      # round to 2 decimals

# To read about a function, type ? and its name:
?round

# Round only when you report a result, not in the middle of a calculation.
# Small rounding errors grow when you keep calculating with them.

# R already knows pi:
pi

# --- Angles ---
# sin(), cos() and tan() expect angles in RADIANS, not degrees.
# The sine of 30 degrees is 0.5, but this is not what you get here:
sin(30)

# Multiply degrees by pi / 180 to get radians:
sin(30 * pi / 180)

# asin() goes the other way, from a sine back to an angle. It also returns
# radians. Multiply by 180 / pi to get degrees:
asin(0.5)
asin(0.5) * 180 / pi

# The same goes for acos() and cos(), and for atan() and tan().

# YOUR TURN 4
# (a) Find the cosine of 60 degrees.                            Check: 0.5
cos_60 <- NA   # replace NA
cos_60

# (b) A flagpole is 10 m tall and the sun is 40 degrees above the horizon.
#     Shadow length = height / tan(solar altitude). Find it.    Check: 11.9
pole_height  <- 10     # in m
sun_altitude <- 40     # in degrees
shadow <- NA   # replace NA
round(shadow, 1)       # in m

# (c) Later, the shadow is 25 m long. The tangent of the solar altitude is now
#     10 / 25. Find the solar altitude, in degrees.             Check: 21.8
altitude_later <- NA   # replace NA
round(altitude_later, 1)


# 5. Vectors ------------------------------------------------------------------

# A vector holds several values. Create one with c(), short for "combine":
hours <- c(6, 9, 12, 15, 18)
wind  <- c(1.5, 2.5, 4.0, 5.0, 3.0)      # wind speed, in m s-1
wind

# R does a calculation for every value in the vector, all at once:
wind * 3.6             # from m s-1 to km h-1
wind^2
wind - 1

# With two vectors of the same length, R pairs them up: first with first,
# second with second, and so on.
c(1, 2, 3) * c(10, 20, 30)

# Some functions turn a whole vector into one number:
length(wind)           # how many values
sum(wind)
mean(wind)
max(wind)

# The order matters. These two are not the same:
sum(wind^2)            # square each value, then add them up
sum(wind)^2            # add them up, then square the total

# --- Select values ---
# By position, with square brackets:
wind[2]                # the second value
wind[c(1, 5)]          # the first and the fifth

# By a condition. Two equal signs == ask the question "is it equal to?":
hours == 12
wind[hours == 12]      # the wind speed at 12:00
wind[wind > 2.8]       # all wind speeds above 2.8 m s-1

# --- Missing values ---
# NA means "missing". Any calculation with NA gives NA:
NA + 5
mean(c(2, NA, 4))

# In Topic 5, the blanks you fill in are NA. If a result shows NA, a blank
# before it is still empty. The YOUR TURN lines in this script work the same way.

# YOUR TURN 5
# A valley is part forest, part grass and part snow. Each surface covers a
# fraction of the area and has its own albedo.
fraction <- c(0.5, 0.3, 0.2)          # forest, grass, snow
albedos  <- c(0.15, 0.25, 0.80)       # forest, grass, snow

# (a) Check that the fractions add up to 1.                     Check: 1
fraction_total <- NA   # replace NA
fraction_total

# (b) Multiply each albedo by its fraction, all in one line.
#                                               Check: 0.075 0.075 0.160
contribution <- NA   # replace NA
contribution

# (c) Add these up to get the albedo of the whole valley.       Check: 0.31
valley_albedo <- NA   # replace NA
valley_albedo

# (d) Select the albedo of snow by its position.                Check: 0.8
snow_albedo <- NA   # replace NA
snow_albedo


# 6. Dates and times ----------------------------------------------------------

# --- Load a package ---
# Packages add extra functions. Load a package once each time you open R.
# lubridate helps with dates. You installed it with the tidyverse.
library(lubridate)

# You may see a message that some objects are "masked". This is normal. It is
# not an error.

# --- Dates ---
# Write a date in quotes as year-month-day, inside as.Date():
field_day <- as.Date("2027-05-10")
field_day

# Day of year (DOY) counts from 1 on January 1:
yday(field_day)

# This works on a vector of dates too:
yday(as.Date(c("2027-02-01", "2027-10-31")))

# You can subtract dates:
as.Date("2027-10-31") - as.Date("2027-05-10")

# --- Times as decimal hours ---
# 14:30 is 14.5 hours, not 14.30. Divide minutes by 60 to get hours:
14 + 30/60
9 + 12/60              # 09:12

# Match the units before you add or subtract:
start    <- 14         # in hours
duration <- 45         # in minutes
start + duration / 60  # in hours

# This function turns decimal hours back into a clock time. The study questions
# give you the same one. Run it now. Section 8 explains how functions work.
show_time <- function(hours) format(hms::as_hms(round(hours * 3600)))

show_time(14.5)
show_time(start + duration / 60)

# YOUR TURN 6
# (a) Find the day of year of March 1, 2027.                    Check: 60
doy_march1 <- NA   # replace NA
doy_march1

# (b) The sun rises at 06:48 and sets at 17:24. Write both times as decimal
#     hours, then find the length of the day.                   Check: 10.6
sunrise <- NA   # replace NA
sunset  <- NA   # replace NA
day_length <- NA   # replace NA
day_length             # in hours

# (c) It is 14:00. A storm is 45 km away and moves towards you at 10 m s-1.
#     When does it arrive?
#     Hint: work in metres and seconds, then convert to hours.  Check: 15:15:00
travel_time <- NA   # replace NA
arrival     <- NA   # replace NA
travel_time            # in s
show_time(arrival)


# 7. Data frames --------------------------------------------------------------

# A data frame is a table. Each column is a vector, and all of the columns have
# the same length. Study question answers often go in one.
tower <- data.frame(
  hour   = c(6, 9, 12, 15, 18),
  K_down = c(50, 420, 710, 480, 60),     # incoming short-wave, in W m-2
  K_up   = c(12, 88, 142, 101, 15)       # reflected short-wave, in W m-2
)
tower

# Use $ to take out one column:
tower$K_down
max(tower$K_down)

# Use $ and a new name to add a column:
tower$K_net <- tower$K_down - tower$K_up
tower

# Select rows with a condition. Note the comma before the closing bracket:
tower[tower$hour == 12, ]

# YOUR TURN 7
# Two days of measurements at a weather station:
station <- data.frame(
  day      = c("Monday", "Tuesday"),
  temp_max = c(8.4, 5.1),                # in degrees C
  temp_min = c(-1.6, -3.9)               # in degrees C
)

# (a) Add a column with the daily temperature range (maximum minus minimum).
#                                                               Check: 10 9
station$range <- NA   # replace NA
station

# (b) Find the average of the two maximum temperatures.         Check: 6.75
mean_max <- NA   # replace NA
mean_max


# 8. Writing your own functions -----------------------------------------------

# If you need the same calculation several times, turn it into a function.
# This one converts degrees C to kelvin:
to_kelvin <- function(celsius) celsius + 273.15

#   to_kelvin           the name you choose
#   function(celsius)   the input, called "celsius" inside the function
#   celsius + 273.15    the calculation. Its result is what you get back.

# Running the line above only creates the function. Now use it:
to_kelvin(20)
to_kelvin(c(-10, 0, 10))

# These two are in the study questions too:
to_radians <- function(degrees) degrees * pi / 180
to_degrees <- function(radians) radians * 180 / pi

sin(to_radians(30))

# You can put one function inside another. R works from the inside out:
to_degrees(asin(0.5))

# A longer function goes between { and }. This one has two inputs. It gives the
# long-wave radiation emitted by a surface (the Stefan-Boltzmann law):
emitted <- function(temp_K, emissivity) {
  sigma <- 5.67e-8     # Stefan-Boltzmann constant, in W m-2 K-4
  emissivity * sigma * temp_K^4
}

emitted(300, 0.95)              # in W m-2
emitted(to_kelvin(20), 0.95)    # 20 degrees C, converted first

# --- Equations that don't fit on one line ---
# End each line with the operator (+, -, *). Then R knows that more is coming:
total <- 10 +
  20 +
  30
total

# If the operator starts the next line instead, R thinks you were finished.
# You get no error, only a wrong result:
total_wrong <- 10
  + 20
total_wrong

# YOUR TURN 8
# (a) Write a function that converts km h-1 to m s-1. Divide by 3.6.
#     Replace NA after function(kmh).
to_ms <- function(kmh) NA   # replace NA
to_ms(36)              #                                        Check: 10
to_ms(c(18, 72))       #                                        Check: 5 20

# (b) Use to_ms() to convert a wind gust of 90 km h-1.          Check: 25
gust <- NA   # replace NA
gust                   # in m s-1


# 9. Rearranging equations ----------------------------------------------------

# In many study questions, the value you need is not on its own in the equation.
# Rearrange on paper first. Then type the result into R.

# Example: a surface emits 420 W m-2. How warm is it, if E = sigma * T^4?
#   Step 1  Divide both sides by sigma:           E / sigma = T^4
#   Step 2  Take both sides to the power 1/4:     (E / sigma)^(1/4) = T
E     <- 420         # in W m-2
sigma <- 5.67e-8     # in W m-2 K-4

surface_temp <- (E / sigma)^(1/4)
surface_temp             # in K
surface_temp - 273.15    # in degrees C

# Check it: put your answer back into the original equation. You should get E.
sigma * surface_temp^4

# How to undo each operation:
#   +          use  -
#   *          use  /
#   ^2         use  sqrt(), or ^(1/2)
#   ^n         use  ^(1/n)
#   sin()      use  asin()
#   exp()      use  log()

# YOUR TURN 9
# (a) A field absorbs 450 W m-2 out of an incoming 600 W m-2.
#     The equation is  K_abs = K_in * (1 - alpha).
#     Rearrange it to find the albedo, alpha.                   Check: 0.25
K_abs <- 450           # in W m-2
K_in  <- 600           # in W m-2
alpha <- NA   # replace NA
alpha

# (b) Put alpha back into the equation. Do you get 450?         Check: 450
K_abs_check <- NA   # replace NA
K_abs_check

# (c) The power P of a wind turbine depends on the wind speed u:  P = b * u^3
#     Rearrange it to find u, for P = 4000 W and b = 32.        Check: 5
P_turbine <- 4000      # in W
b         <- 32        # in W per (m s-1)^3
u_turbine <- NA   # replace NA
u_turbine              # in m s-1


# 10. Plan, code, check -------------------------------------------------------

# This is how to work through a whole question by yourself. From Topic 5 on, you
# do more and more of this without help.

# --- A worked example ---
# Question: At noon, a field receives 600 W m-2 of short-wave radiation and
# 330 W m-2 of long-wave radiation. Its albedo is 0.20 and its surface is at
# 25 degrees C. Calculate the net radiation. Assume an emissivity of 1.
#
# Equation: Q_net = K_down * (1 - albedo) + L_down - sigma * T^4
# (You will meet this equation later in the course.)

# PLAN
#   1. Write down what we know, with units.
#   2. Convert the surface temperature to kelvin.
#   3. Calculate the short-wave part and the long-wave part.
#   4. Add them up.

# CODE
# 1. What we know
K_down_day    <- 600        # in W m-2
L_down_day    <- 330        # in W m-2
albedo_day    <- 0.20       # no units
surface_C_day <- 25         # in degrees C
sigma         <- 5.67e-8    # in W m-2 K-4

# 2. Convert to kelvin
surface_K_day <- surface_C_day + 273.15

# 3. Short-wave and long-wave parts
K_net_day <- K_down_day * (1 - albedo_day)         # in W m-2
L_net_day <- L_down_day - sigma * surface_K_day^4  # in W m-2

# 4. Add them up
Q_net_day <- K_net_day + L_net_day
round(Q_net_day)            # in W m-2

# CHECK
#   - Units: every term is in W m-2, so we can add them.
#   - Size: the result is less than the 600 W m-2 that comes from the sun.
#   - Sign: positive, so the surface gains energy. That makes sense at noon.
#   - Steps: look at K_net_day and L_net_day too, not only at the final result.
K_net_day
L_net_day

# YOUR TURN 10
# Now the same field at night. There is no short-wave radiation. The field
# receives 280 W m-2 of long-wave radiation, and its surface is at 5 degrees C.
# Calculate the net radiation.                                  Check: -59
#
# This time there are no blanks. Give your night variables new names, such as
# Q_net_night, so that you don't overwrite the daytime results.

# PLAN (write your steps here as comments)


# CODE


# CHECK (is the sign what you expect at night?)


# 11. Error messages ----------------------------------------------------------

# Everyone gets errors, all the time. Read the message: it often tells you what
# to fix. Each line below has one mistake. Remove the first # from a line, run
# it, read the message, then put the # back.

# (a) A name with a typing mistake: "object 'Wind_speed' not found"
# Wind_speed * 2

# (b) A missing multiplication sign: "unexpected symbol"
# 2wind_speed

# (c) One parenthesis too many: "unexpected ')'"
# (3 + 4)) * 2

# (d) A misspelled function: "could not find function "squrt""
# squrt(16)

# (e) Text used as a number: "non-numeric argument to binary operator"
# "5" + 3

# --- The Console shows + instead of > ---
# R is waiting for the rest of a line, often because of a missing ")" or quote.
# Click in the Console and press Esc. Then fix the line and run it again.

# --- No error, but the result looks wrong ---
#   - Shows NA: a blank or a variable before it is still NA.
#   - Wrong by 10, 60, 100, 1000 or 3600: check the units (Section 3).
#   - Strange result from sin() or cos(): degrees or radians? (Section 4)
#   - Wrong sign: did you subtract in the same order everywhere? (Section 3)
#   - Still wrong: run the calculation one part at a time.

# YOUR TURN 11
# This code runs without an error, but the result is wrong. A pond is 40 cm deep
# and covers 200 square metres. Its volume should be 80 cubic metres.
# Find the mistake and fix it.                                  Check: 80
pond_depth  <- 40      # depth of the pond
pond_area   <- 200     # in m2
pond_volume <- pond_depth * pond_area
pond_volume            # in m3


# 12. From this script to the study question files ----------------------------

# This file is an R script (.R): only code and comments. The study questions are
# R Markdown files (.Rmd). The R code is the same, with three differences:
#
#   - Code goes in gray boxes called chunks. Click the green arrow at the top
#     right of a chunk to run it.
#   - Text outside the chunks is normal text. That is where you write your
#     answers in words, without a #.
#   - The Knit button turns the file into an HTML page. Knit starts from an empty
#     R session and runs all of your code from top to bottom. So everything you
#     use must be created in the file itself, in the right order.
#
# You can test this script the same way. Click Session > Restart R, then run
# everything from the top (Ctrl + Shift + Enter, or Cmd + Shift + Enter).
#
# NEXT STEP
#   Open Study Questions - Topic 4.Rmd from myCourses. All of its code is
#   written for you. Read each line and see how much you now recognize.
#
# STILL STUCK?
#   Post the full error message and the line of code in the Discussion Forums on
#   myCourses, or bring your laptop to office hours.
