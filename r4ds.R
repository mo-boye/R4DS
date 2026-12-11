
# 2 - Workflow: basics ----------------------------------------------------
# Why does this code not work?
my_variable <- 10
my_varıable
#> Error:
#> ! object 'my_varıable' not found
# because in the second prompt, variable is misspelled.

# Tweak each of the following R commands so that they run correctly:
libary(todyverse)
library(tidyverse)

ggplot(dTA = mpg) + 
  geom_point(maping = aes(x = displ y = hwy)) +
  geom_smooth(method = "lm)"

ggplot(data = mpg, aes(x = displ, y = hwy)) + 
  geom_point() +
  geom_smooth(method = "lm")

# Press Option + Shift + K / Alt + Shift + K. What happens? How can you get to the same place using the menus?  
# shortcut opens keyboard shortcut overview. Also available over "Tools".

# 3 - Data Transformation -------------------------------------------------
library(tidyverse)
library(nycflights13)

# find all flights that meet the condition:
  # Had an arrival delay of two or more hours
  flights |>
    filter(arr_delay >= 120)
  
  # Flew to Houston (IAH or HOU)
  flights |>
    filter(dest == "IAH" | dest == "HOU")
  
  # Were operated by United, American, or Delta
  flights |>
    filter(carrier == "UA" | carrier == "AA" | carrier == "DL")
  
  # Departed in summer (July, August, and September)
  flights |>
    filter(month == 7 | month == 8 | month == 9)
  
  # Arrived more than two hours late but didn’t leave late
  flights |>
    filter(arr_delay > 120 & dep_delay <= 0)
  
  # Were delayed by at least an hour, but made up over 30 minutes in flight
  flights |>
    filter(dep_delay >= 60 & (dep_delay - arr_delay >= 30))
  
  # Sort flights to find the flights with the longest departure delays
  flights |>
    arrange(desc(dep_delay))
  
  # Find the flights that left earliest in the morning
  flights |>
    arrange(dep_time)
  
  # Sort flights to find the fastest flights
  flights |>
    arrange(distance / air_time)
  
  # Was there a flight on every day of 2013?
  flights |>
    filter(year == 2013) |>
    distinct(month, day)
  # yes, because there are 365 rows
  
  # Which flights traveled the farthest distance?
  flights |>
    arrange(desc(distance))
  
  # Which traveled the least distance?
  flights |>
    arrange(distance)
  
  # Compare dep_time, sched_dep_time, and dep_delay. How would you expect those three numbers to be related?
  flights |>
    mutate(dep_delay = dep_time - sched_dep_time)
  
  # Brainstorm as many ways as possible to select dep_time, dep_delay, arr_time, and arr_delay from flights.
  flights |>
    select(dep_time, dep_delay, arr_time, arr_delay)
  
  # What happens if you specify the name of the same variable multiple times in a select() call?
  flights |>
    select(day, day)
  
  # What does the any_of() function do? Why might it be helpful in conjunction with this vector?  
  variables <- c("year", "month", "day", "dep_delay", "arr_delay")
  flights |>
    select(any_of(variables))
  
  # Does the result of running the following code surprise you? How do the select helpers deal with upper and lower case by default? How can you change that default?
  flights |>
    select(contains("TIME"))
  # usually, they ignore case. How to change:
  flights |>
    select(contains("TIME", ignore.case = FALSE))
  
  # Rename air_time to air_time_min to indicate units of measurement and move it to the beginning of the data frame.
  flights |>
    rename(air_time_min = air_time) |>
    relocate(air_time_min)
  
  # Why doesn’t the following work, and what does the error mean?
    # flights |> 
  # select(tailnum) |> 
  # arrange(arr_delay)
  #> Error in `arrange()`:
  #> ℹ In argument: `..1 = arr_delay`.
  #> Caused by error:
  #> ! object 'arr_delay' not found
  #> 
  #> because only the tailnum variable is selected, and therefore cannot be found.
  
  # Which carrier has the worst average delays? Challenge: can you disentangle the effects of bad airports vs. bad carriers? Why/why not? 
  flights |>
    summarise(
      avg_delay = mean(arr_delay, na.rm = TRUE),
      .by      = carrier
      )
  
  # Find the flights that are most delayed upon departure to each destination.
  flights |>
    summarize(
      avg_delay = mean(dep_delay, na.rm = TRUE),
      .by       = dest
    ) |>
    arrange(desc(avg_delay))
  
  # How do delays vary over the course of the day? Illustrate your answer with a plot.
  flights |>
    summarize(
      avg_delay = mean(dep_delay, na.rm = TRUE),
      .by       = hour
    ) |>
    arrange(hour) |>
    ggplot(aes(x = hour, y = avg_delay)) +
    geom_line() +
    geom_point()

  # What happens if you supply a negative n to slice_min() and friends?
  flights |>
    group_by(day) |>
    slice_sample(n = -1)
  # it doesn't slice at all
  
# 4 - Workflow: Code Style ------------------------------------------------
  library(tidyverse)
  library(nycflights13)
  
  # Restyle the following pipelines following the guidelines above.
  flights|>filter(dest=="IAH")|>group_by(year,month,day)|>summarize(n=n(),
  delay=mean(arr_delay,na.rm=TRUE))|>filter(n>10)
  
  flights |>
    filter(dest == "IAH") |>
    group_by(year, month, day) |>
    summarise(
      n = n(),
      delay = mean(arr_delay, na.rm = TRUE)
    ) |>
    filter(n > 10)
  
  flights|>filter(carrier=="UA",dest%in%c("IAH","HOU"),sched_dep_time>
  0900,sched_arr_time<2000)|>group_by(flight)|>summarize(delay=mean(
  arr_delay,na.rm=TRUE),cancelled=sum(is.na(arr_delay)),n=n())|>filter(n>10)
  
  flights |>
    filter(
      carrier == "UA",
      dest %in% c("IAH", "HOU"),
      sched_dep_time > 0900,
      sched_arr_time < 2000
    ) |>
    group_by(flight) |>
    summarise(
      delay = mean(arr_delay, na.rm = TRUE),
      cancelled = sum(is.na(arr_delay)),
      n = n()
    ) |>
    filter(n > 10)
  
# 5 - Data Tidying --------------------------------------------------------

# Extract the number of TB cases per country per year.



# 6 - Workflow: scripts and projects --------------------------------------
# misc exercises ----------------------------------------------------------



students <- students |>
  janitor::clean_names() |>
  mutate(
    meal_plan = factor(meal_plan),
    age = parse_number(if_else(age == "five", "5", age))
  )


ggplot(mpg, aes(x = displ, y = hwy) +
        geom_point(shape = 24, color = pink
      ))

ggplot(mpg, aes(x = displ, y = hwy, colour = drv)) +
  geom_point() +
  geom_smooth(aes(linetype = drv))


ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(size = 5) +
  geom_smooth(aes(group = drv), se = FALSE)

ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point(aes(color = drv), size = 3) +
  geom_point(colour = "white", alpha = 0.5, size = 5)

ggplot(mpg, aes(x = displ, y = hwy)) +
  geom_point() +
  facet_grid(~cyl)

nz <- map_data("nz")
ggplot(nz, aes(x = long, y = lat, group = group)) +
  geom_polygon(fill = "white", color = "black") +
  coord_quickmap()

unusual <- diamonds |>
  filter(y > 30 | y < 3) |>
  select(price, x, y, z) |>
  arrange(y)

diamonds_xyz <- diamonds |>
  pivot_longer(
    cols = c(x, y, z),
    names_to = "dimensions",
    values_to = "value"
  )

ggplot(diamonds_xyz, aes(x = value)) +
  geom_histogram(bins = 100) +
  facet_grid(dimensions ~ .) +
  xlim(15)

ggplot(diamonds, aes(x = price)) +
  geom_histogram(binwidth = 10)

diamonds |>
  filter(carat == 0.99 | carat == 1.00) |>
  summarize(n(), .by = carat)

ggplot(diamonds, aes(x = price, y = carat)) +
  geom_point(alpha = 0.1) +
  geom_smooth()

ggplot(diamonds, aes(x = price, y = fct_reorder(clarity, price, median))) +
  geom_boxplot()

ggplot(diamonds, aes(x = price)) +
  geom_density(aes(color = cut))

ggplot(diamonds, aes(x = color)) +
  geom_bar(aes(fill = cut))

diamonds |>
  count(color, cut)



flights |>
  mutate(
    cancelled = is.na(dep_time)
  ) |>
  ggplot(aes(x = sched_dep_time, color = cancelled)) +
           geom_freqpoly(binwidth = 25) +
  facet_grid(cancelled ~ ., scales = "free_y")


flights |>
  mutate(avg_dep_delay = mean(dep_delay)) |>
  summarise(avg_dep_delay, .by = month)

delay_dest_month <- flights |>
  group_by(dest, month) |>
  filter(sum(n_flights, na.rm = TRUE) >= 100) |>
  summarize(
    avg_dep_delay = mean(dep_delay, na.rm = TRUE),
    n_flights = n(),
    .groups = "drop"
  ) |>
  ungroup() |>
  arrange(desc(avg_dep_delay))

  ggplot(delay_dest_month, aes(x = factor(month), y = dest, fill = avg_dep_delay)) +
  geom_tile()
  
  
  smaller <- diamonds |>
    filter(carat < 3)
  
  ggplot(smaller, aes(x = carat, y = price)) +
    geom_point(alpha = 1/100) +
    scale_x_log10() +
    scale_y_log10()
  
  ggplot(smaller, aes(x = carat, y = price)) +
    geom_bin2d(bins = 100)
  
  ggplot(smaller, aes(x = price, y = carat)) +
    geom_boxplot(aes(group = cut_width(price, 1000)))
  
  ggplot(smaller, aes(x = price, y = carat)) +
    geom_hex(aes(group = cut))
  
  
  ggplot(mpg, aes(x = cty, y = hwy, color = drv)) +
    geom_point() +
    labs(
      x = "city",
      y = "highway",
      title = "MPG Test",
      caption = "n=100",
      color = "drivetrain",
      shape = "drivetrain"
    ) +
    scale_y_continuous(
      breaks = seq(10, 45, by = 2.5),
      labels = NULL
      ) +
    scale_color_discrete(
      labels = NULL
    ) +
    theme(legend.position = "bottom") +
    guides(
      color = guide_legend(nrow = 1, override.aes = list(size = 5))
           )
  # warum "list"?
  
  ggplot(diamonds, aes(x = carat, y = price)) +
    geom_point(aes(color = cut), alpha = 1/20) +
    guides(color = guide_legend(override.aes = list(alpha = 1))) +
    scale_y_continuous(
      labels = label_dollar()
    ) +
    labs(
      y = "price ($)"
    ) +
    theme_bw()
  
  
  
presidential_plot <- presidential |>
    mutate(id = 33 + row_number())

    ggplot(presidential_plot, aes(x = start, y = id, color = party)) +
    geom_point() +
    geom_segment(aes(xend = end, yend = id)) +
    scale_x_date(date_breaks = "4 years", date_labels = "'%y") +
    scale_y_continuous(
      breaks = presidential_plot$id
    ) +
    scale_color_manual(values = c(Republican = "#E81B23", Democratic = "#00AEF3")) +
    geom_label_repel(
      data = presidential_plot,
      aes(x = start, y = id, label = name),
      size = 3,
      nudge_y = 1
    ) +
    labs(
      y = "president ID"
    )

    
# Layout
    
    p1 <- ggplot(mpg, aes(x = displ, y = hwy)) + 
      geom_point() +
      labs(title = "Plot 1") +
      annotate(
        geom = "label", x = 0, y = 45,
        label = "A",
        hjust = "left"
        )
      
    p2 <- ggplot(mpg, aes(x = drv, y = hwy)) + 
      geom_boxplot() + 
      labs(title = "Plot 2")
    p3 <- ggplot(mpg, aes(x = cty, y = hwy)) + 
      geom_point() + 
      labs(title = "Plot 3")
    
    p1 / (p2 | p3)
    
    

# 12 - Locical Vectors ----------------------------------------------------
    library(tidyverse)
    library(nycflights13)
    
    y <- sqrt(2)^2
    near(y, 2)
    
  na_flights <- flights |>
      mutate(
        na_dep_time = is.na(dep_time),
        na_dep_delay = is.na(dep_delay),
        .keep = "used"
      )
  na_flights |>
      count(na_dep_time, na_dep_delay) |>
      filter(
        na_dep_time & na_dep_delay
      )
  
  # arr_delay is missing, dep_delay is not:
  flights |>
    filter(
      is.na(arr_delay) & dep_delay != "NA"
    )
  
  # neither arr_time nor sched_arr_time is missing, but arr_delay is:
  flights |>
    filter(
      is.na(arr_delay) & arr_time != "NA" & sched_arr_time != "NA"
    )
  # or:
  flights |>
    filter(
      is.na(arr_delay) & !is.na(arr_time) & !is.na(sched_arr_time)
    )
  
  # How many flights have a missing dep_time? What other variables are missing in these rows? What might these rows represent?
  flights |>
    count(is.na(dep_time))
  
  flights |>
    filter(is.na(dep_time))
  # 8255 flight are missing dep_time. Also missing: dep_delay, arr_time, arr_delay, air_time. Might represent cancelled flights.
  
  # Assuming that a missing dep_time implies that a flight is cancelled, look at the number of cancelled flights per day. Is there a pattern? Is there a connection between the proportion of cancelled flights and the average delay of non-cancelled flights?
  # cancelled flights per day
   daily_flights <- flights |>
    group_by(year, month, day) |>
    summarise(
      cancelled = sum(is.na(dep_time)),
      n_flights = n(),
      prop_cancelled = cancelled / n_flights,
      mean_dep_delay = mean(dep_delay, na.rm = TRUE),
    )
  
  # pattern
  ggplot(daily_flights, aes(x = day, y = cancelled)) +
    geom_line()
  
  # relationship
  ggplot(daily_flights, aes(x = prop_cancelled, y = mean_dep_delay)) +
    geom_point(alpha = 0.5) +
    geom_smooth() +
    coord_cartesian(xlim = c(0, 0.25), ylim = c(0, 75))
    
  
  # which numbers between 0 and 20 are even?
  numbers <- c(0:20)
  if_else(numbers %% 2 == 0, "even", "odd")
  
  # Given a vector of days like x <- c("Monday", "Saturday", "Wednesday"), use an if_else() statement to label them as weekends or weekdays.
  days <- c("Monday", "Saturday", "Wednesday")
  if_else(days %in% c("Saturday", "Sunday"), "Weekend", "Weekday")
     
  # Use if_else() to compute the absolute value of a numeric vector called x.
  x <- c(-3:3)
  if_else(x < 0, -x, x)
  
  # Write a case_when() statement that uses the month and day columns from flights to label a selection of important US holidays
  # (e.g., New Years Day, 4th of July, Thanksgiving, and Christmas). First create a logical column that is either TRUE or FALSE,
  # and then create a character column that either gives the name of the holiday or is NA.
  
 holidays <- flights |>
    mutate(
      holiday = (month == 1 & day == 1) |
                (month == 7 & day == 4) |
                (month == 12 & day == 24),
      .keep = "used",
   holiday_name = case_when(
     (month == 1 & day == 1)   ~ "New Year's Day",
     (month == 7 & day == 4)   ~ "4th of July",
     (month == 12 & day == 24) ~ "Christmas",
     TRUE         ~ NA_character_
   )
    )
 holidays |>
   distinct()
 
 
# 13 - Numbers ------------------------------------------------------------
 library(tidyverse)
 library(nycflights13)
 
 # How can you use count() to count the number of rows with a missing value for a given variable?
 flights |>
   count(is.na(dep_time))
 
 # Expand the following calls to count() to instead use group_by(), summarize(), and arrange():
 # 1. flights |> count(dest, sort = TRUE)
 flights |>
   group_by(dest) |>
   summarise(
     n = n()
   ) |>
   arrange(desc(n))
 
 # 2. flights |> count(tailnum, wt = distance)
 flights |>
   group_by(tailnum) |>
   summarise(
     total_dist = sum(distance)
   ) |>
   arrange(desc(total_dist))
 
 # Currently dep_time and sched_dep_time are convenient to look at, but hard to compute with because they’re not really continuous numbers.
 # You can see the basic problem by running the code below: there’s a gap between each hour.
 # Convert them to a more truthful representation of time (either fractional hours or minutes since midnight).
 flights |>
   filter(month == 1, day == 1) |> 
   mutate(
     hour_dep   = sched_dep_time %/% 100,
     minute_dep = sched_dep_time %% 100,
     minutes    = hour_dep * 60 + minute_dep,
   ) |>
   ggplot(aes(x = minutes, y = dep_delay)) +
   geom_point() +
   geom_smooth() +
   coord_cartesian(ylim = c(0, 200))
 
  # Round dep_time and arr_time to the nearest five minutes.
 flights |>
   mutate(
     dep_time_rounded = round(dep_time / 5) * 5,
     arr_time_rounded = round(arr_time / 5) * 5,
     .keep = "used"
   )
 
 # Find the 10 most delayed flights using a ranking function. How do you want to handle ties? Carefully read the documentation for min_rank().
 flights |>
   mutate(
     delay_rank = min_rank(desc(dep_delay)),
     .keep = "used"
   ) |>
   arrange(delay_rank)
 
 # Which plane (tailnum) has the worst on-time record?
 flights |>
   group_by(tailnum) |>
   summarise(
     n_delayed = sum(dep_delay > 0, na.rm = TRUE),
     n = n(),
     prop_delayed = n_delayed / n
   ) |>
   mutate(
     delay_rank = min_rank(desc(prop_delayed))
   ) |>
   arrange(delay_rank)
 
 # What time of day should you fly if you want to avoid delays as much as possible?
 flights |>
   mutate(
     hour_dep   = sched_dep_time %/% 100
   ) |>
   group_by(hour_dep) |>
   summarise(
     avg_dep_delay = mean(dep_delay, na.rm = TRUE)
   ) |>
   ggplot(aes(x = hour_dep, y = avg_dep_delay)) +
   geom_point() +
   geom_line()
 # you should fly at 5 in the morning
 
 # For each destination, compute the total minutes of delay.
 # For each flight, compute the proportion of the total delay for its destination.
 flights |>
   group_by(dest) |>
   summarise(
     total_delay = sum(arr_delay, na.rm = TRUE),
     .groups = "drop"
   )
 
 flights |>
   group_by(dest) |>
   mutate(
     total_delay = sum(arr_delay, na.rm = TRUE),
     prop_arr_delay = arr_delay / total_delay,
     .keep = "used"
   ) 
 
 # Delays are typically temporally correlated: even once the problem that caused the initial delay has been resolved,
 # later flights are delayed to allow earlier flights to leave. Using lag(), explore how the average flight delay for an hour
 # is related to the average delay for the previous hour.
 flights |> 
   mutate(hour = dep_time %/% 100) |> 
   group_by(year, month, day, hour) |> 
   summarize(
     curr_dep_delay = mean(dep_delay, na.rm = TRUE),
     n = n(),
     .groups = "drop"
   ) |> 
   mutate(
     prev_dep_delay = lag(curr_dep_delay)
   ) |>
   filter(n > 5) |>
   ggplot(aes(x = curr_dep_delay, y = prev_dep_delay)) +
   geom_point(alpha = 0.3) +
   scale_x_continuous(limits = c(0, 300)) +
   geom_smooth()
 
 # Look at each destination. Can you find flights that are suspiciously fast (i.e. flights that represent a potential data entry error)?
 flights |>
   group_by(dest) |>
   filter(air_time <= 20)
 
 # Compute the air time of a flight relative to the shortest flight to that destination. Which flights were most delayed in the air?
 flights |>
   filter(!is.na(air_time)) |>
   group_by(dest) |>
   mutate(
     shortest     = min(air_time, na.rm = TRUE),
     rel_air_time = air_time / shortest,
     .keep = "used", tailnum
   ) |>
   ungroup() |>
   arrange(desc(rel_air_time))
   
  # Find all destinations that are flown by at least two carriers.
  # Use those destinations to come up with a relative ranking of the carriers based on their performance for the same destination.
destinations <- flights |>
   group_by(dest) |>
   summarize(
     n_carrier = n_distinct(carrier),
     .groups   = "drop"
   ) |>
   filter(n_carrier >= 2)

carrier_ranks <- flights |>
  filter(dest %in% destinations$dest) |>
  group_by(dest, carrier) |>
  summarise(
    avg_arr_delay = mean(arr_delay, na.rm = TRUE)
  ) |>
  group_by(dest) |>
  mutate(
    rank = min_rank(avg_arr_delay)
  ) |>
  arrange(dest, rank)

 # Brainstorm at least 5 different ways to assess the typical delay characteristics of a group of flights.
mean(arr_delay)
median(arr_delay)
group_by(carrier)
group_by(dest)
arrange(time_hour)

 # When is mean() useful? When is median() useful? When might you want to use something else?
 # mean(), if there are no outliers or you want information about the ouliers;
 # median(), if you want to exclude the ouliers
 # quantiles, if you want the likeliest scenario

 # Should you use arrival delay or departure delay? Why might you want to use data from planes?
 # arr_delay, because that is what passengers care about
 # because there might be correlations between e.g. the model and delays

 # Which destinations show the greatest variation in air speed?
flights |>
  group_by(dest) |>
  mutate(
    speed = distance / air_time,
    .keep = "used"
  ) |>
  summarise(
    speed_variation = sd(speed, na.rm = TRUE)
  )

 # Create a plot to further explore the adventures of EGE. Can you find any evidence that the airport moved locations?
 # Can you find another variable that might explain the difference?
flights |>
  filter(dest == "EGE" & origin == "JFK") |>
  group_by(month) |>
  summarise(
    dist = mean(distance)
  ) |>
  arrange(origin)

 # ?????
# 14 - Strings ------------------------------------------------------------
library(tidyverse)
library(babynames)
library(patchwork)

# Create strings that contain the following values:
# He said "That's amazing!"
str1 <- r"(He said "That's amazing!")"

# \a\b\c\d
str2 <- r"(\a\b\c\d)"

# \\\\\\
str3 <- r"(\\\\\\)"

# When computing the distribution of the length of babynames, why did we use wt = n?
# To get the sum of babies for each name, not only the number of combinations of name, year & sex

# Use str_length() and str_sub() to extract the middle letter from each baby name.
# What will you do if the string has an even number of characters?
babynames |>
  mutate(
    length = str_length(name)
  ) |>
  mutate(
    middle = if_else(
      length %% 2 == 0, str_sub(name, length / 2, length / 2 + 1), str_sub(name, length / 2, length / 2)
    )
  )
# this code extracts the 2 middle letters in case the name has an even number of letters.

# Are there any major trends in the length of babynames over time?
babynames |>
  mutate(
    length = str_length(name)
  ) |>
  group_by(year) |>
  summarize(
    avg_length = mean(str_length(name))
  ) |>
  ggplot(aes(x = year, y = avg_length)) +
  geom_point() +
  geom_line() +
  scale_x_continuous(breaks = seq(0, 2020, by = 10))
# yes: average length has been rising from 1880 until 1990, since then it has been falling again.

# What about the popularity of first and last letters?
first <- babynames |>
  mutate(
    first = str_sub(name, 1, 1)
  ) |>
  summarize(
    first_n = sum(n),
    .by     = c(first, year)
  ) |>
  slice_max(first_n, by = year, with_ties = TRUE)

last <- babynames |>
  mutate(
    last = str_sub(name, -1, -1)
  ) |>
  summarise(
    last_n = sum(n),
    .by    = c(last, year)
  ) |>
  slice_max(last_n, by = year, with_ties = TRUE)

p1 <- ggplot(first, aes(x = year, y = first, fill = first_n)) +
  geom_tile() +
  labs(
    y     = "First Letter",
    title = "most popular first letters of baby names over time",
    fill  = "number"
  )

p2 <- ggplot(last, aes(x = year, y = last, fill = last_n)) +
  geom_tile() +
  labs(
    y = "Last Letter",
    title = "most popular last letters of baby names over time",
    fill  = "number"
  )

p1 / p2
  
# 15 - Regular Expressions ------------------------------------------------
library(tidyverse)
library(babynames)

# What baby name has the most vowels? What name has the highest proportion of vowels? (Hint: what is the denominator?)
vowels <- babynames |>
   summarize(
     name_n = sum(n),
     .by = name
   ) |>
  mutate(
    vowels = str_count(name, "[aeiouAEIOU]"),
    length = str_length(name),
    vowels_prop = vowels / length
  ) |>
  arrange(desc(vowels))
vowels |>
  arrange(desc(vowels_prop))

# Replace all forward slashes in "a/b/c/d/e" with backslashes.
slashes <- "a/b/c/d/e"
slashes |>
  str_replace_all("/", "\\\\")

# How would you match the literal string "'\? How about "$^$"?
# fixed(r"("'\)"); fixed("$^$")

# Explain why each of these patterns don’t match a \: "\", "\\", "\\\".
# to match a literal \ in a regex, you need to first escape the backshlash so it reads as a backslash in a string \\,
# then double it again so it reads as a backslash in a regex \\\\.

# Given the corpus of common words in stringr::words, create regular expressions that find all words that:
# Start with “y”.
str_view(words, "^y")
# Don’t start with “y”.
str_view(words, "^[^y]")
# End with “x”.
str_view(words, "x$")
# Are exactly three letters long. (Don’t cheat by using str_length()!)
str_view(words, "^[A-Za-z]{3}$")
# Have seven letters or more.
str_view(words, "^[A-Za-z]{7,}$")
# Contain a vowel-consonant pair.
str_view(words, "[AEIOUaeiou][^AEIOUaeiou]")
# Contain at least two vowel-consonant pairs in a row.
str_view(words, "([AEIOUaeiou][^AEIOUaeiou]){2,}")
# Only consist of repeated vowel-consonant pairs.
str_view(words, "^([AEIOUaeiou][^AEIOUaeiou])+$")
# Create 11 regular expressions that match the British or American spellings for each of the following words:
# airplane/aeroplane, aluminum/aluminium, analog/analogue, ass/arse, center/centre, defense/defence, donut/doughnut,
# gray/grey, modeling/modelling, skeptic/sceptic, summarize/summarise. Try and make the shortest possible regex!
str_view(words, "airplane|aeroplane")
str_view(words, "aluminum|aluminium")
str_view(words, "analogu?e?")
#...

# 16 - Factors ------------------------------------------------------------
library(tidyverse)

# Explore the distribution of rincome (reported income). What makes the default bar chart hard to understand? How could you improve the plot?
rincome_summary <- gss_cat |>
  mutate(
    rincome = fct_relevel(rincome, "Not applicable")
  ) |>
  ggplot(aes(x = rincome)) +
  geom_bar()
# too many levels for x-axis, inconsistent naming of levels, many levels that do not give $ values, ranked from highest to lowest. Improvement:

  
  
# What is the most common relig in this survey?
gss_cat |>
  group_by(relig) |>
  summarise(n_relig = n()) |>
  arrange(desc(n_relig))
# Protestant is most common

# What’s the most common partyid?
gss_cat |>
  group_by(partyid) |>
  summarise(n_partyid = n()) |>
  arrange(desc(n_partyid))
# Independent is most common

# Which relig does denom (denomination) apply to? How can you find out with a table? How can you find out with a visualization?
# table:
gss_cat |>
  group_by(relig, denom) |>
  summarise(
    n = n()
  ) |>
  arrange(denom) |>
  print(n = 20)
# visualization:
gss_cat |>
  group_by(relig, denom) |>
  summarise(
    n = n()
  ) |>
ggplot(aes(x = relig, y = denom, fill = n)) +
  geom_tile()
# denom applies to protestants.

# There are some suspiciously high numbers in tvhours. Is the mean a good summary?
gss_cat |>
  filter(!is.na(tvhours)) |>
  group_by(age) |>
  summarise(
    mean_tv = mean(tvhours),
    median_tv = median(tvhours),
    .groups = "drop"
  ) |>
  ggplot(aes(x = age)) +
  geom_smooth(aes(y = mean_tv, colour = "mean_tv")) +
  geom_smooth(aes(y = median_tv, colour = "median_tv"))
# probably not, since there are quite some people who answered 24 TV hours.

# For each factor in gss_cat identify whether the order of the levels is arbitrary or principled.
# marital: arbitrary;
# race: arbitrary;
# partyid: principled;
# relig: arbitrary;
# denom: arbitrary.

# How have the proportions of people identifying as Democrat, Republican, and Independent changed over time?
gss_cat |>
  mutate(
    partyid = fct_collapse(partyid,
      "rep" = c("Strong republican", "Not str republican"),
      "ind" = c("Independent", "Ind,near rep", "Ind,near dem"),
      "dem" = c("Strong democrat", "Not str democrat"),
      "other" = c("No answer", "Don't know", "Other party")
    )
  ) |>
  count(year, partyid) |>
group_by(year) |>
  mutate(
    prop = n / sum(n)
  ) |>
  ggplot(aes(x = year, y = prop, color = partyid)) +
  geom_line()

# How could you collapse rincome into a small set of categories?
gss_cat |>
  mutate(
    rincome = fct_collapse(rincome,
        "other" = c("No answer", "Don't know", "Refused", "Not applicable"),
        "low" = c("Lt $1000", "$1000 to 2999"),
        "medium" = c("$3000 to 3999", "$4000 to 4999", "$5000 to 5999"),
        "high" = c("$6000 to 6999", "$7000 to 7999", "$8000 to 9999"),
        "very high" = c("$10000 - 14999", "$15000 - 19999", "$20000 - 24999", "$25000 or more")
        )
  )
# 17 - Dates and Times ----------------------------------------------------
library(tidyverse)
library(nycflights13)

make_datetime_100 <- function(year, month, day, time) {
  make_datetime(year, month, day, time %/% 100, time %% 100)
}

flights_dt <- flights |> 
  filter(!is.na(dep_time), !is.na(arr_time)) |> 
  mutate(
    dep_time = make_datetime_100(year, month, day, dep_time),
    arr_time = make_datetime_100(year, month, day, arr_time),
    sched_dep_time = make_datetime_100(year, month, day, sched_dep_time),
    sched_arr_time = make_datetime_100(year, month, day, sched_arr_time)
  ) |> 
  select(origin, dest, ends_with("delay"), ends_with("time"))

# What happens if you parse a string that contains invalid dates?
ymd(c("2010-10-10", "bananas"))
# warning message: "1 failed to parse"

# What does the tzone argument to today() do? Why is it important?
today("UTC")
# because it bypasses the system default, and uses a standard timezone. Otherwise there may be different outputs on different devices at the same time.

# For each of the following date-times, show how you’d parse it using a readr column specification and a lubridate function.
# d1 <- "January 1, 2010"
parse_date(d1, format = "%B %d, %Y")
# d2 <- "2015-Mar-07"
parse_date(d2, format = "%Y-%b-%e")
# d3 <- "06-Jun-2017"
parse_date(d3, format = "%e-%b-%Y")
# d4 <- c("August 19 (2015)", "July 1 (2015)")
parse_date(d4, format = "%B %d (%Y)")
# d5 <- "12/30/14" # Dec 30, 2014
parse_date(d5, format = "%m/%d/%y")
# t1 <- "1705"
parse_time(t1, format = "%H%M")
# t2 <- "11:15:10.12 PM"
parse_time(t2, format = "%H:%M:%OS %p")


flights_dt |>
  count(week = floor_date(dep_time, "week")) |>
  ggplot(aes(x = week, y = n)) +
  geom_line() +
  geom_point()

flights_dt |>
  mutate(dep_hour = hms::as_hms(dep_time - floor_date(dep_time, "day"))) |>
  ggplot(aes(x = dep_hour)) +
  geom_freqpoly(binwidth = 60 * 30)

# How does the distribution of flight times within a day change over the course of the year?
air_time_day <- flights_dt |>
  filter(!is.na(air_time)) |>
  group_by() |>
  

air_time_month <- flights_dt |>
  filter(!is.na(air_time)) |>
  

# Compare dep_time, sched_dep_time and dep_delay. Are they consistent? Explain your findings.
flights_dt |>
  mutate(
    dep_delay_check = 
  )
# ????

# Compare air_time with the duration between the departure and arrival. Explain your findings. (Hint: consider the location of the airport.)
flights_dt |>
  mutate(
    flight_time = as.numeric(arr_time - dep_time)
  ) |>
  filter(!is.na(flight_time), !is.na(air_time)) |>
  ggplot(aes(x = flight_time, y = air_time)) +
  geom_point()
# ?????

# How does the average delay time change over the course of a day? Should you use dep_time or sched_dep_time? Why?
# sched_dep_time should be used, because that way, the delay is not already included, as would be the case with dep_time.
flights_dt |>
  filter(!is.na(sched_dep_time)) |>
  mutate(
    dep_hour = hour(sched_dep_time)
  ) |>
  group_by(dep_hour) |>
  summarise(
    avg_delay = mean(dep_delay)
  ) |>
  ggplot(aes(x = dep_hour, y = avg_delay)) +
  geom_line() +
  geom_point()

# On what day of the week should you leave if you want to minimise the chance of a delay?
flights_dt |>
  mutate(
    weekday = wday(floor_date(dep_time, "day"))
  ) |>
  group_by(weekday) |>
  summarise(
    avg_delay = mean(dep_delay, na.rm = TRUE)
  ) |>
  ggplot(aes(x = weekday, y = avg_delay)) +
  geom_line() +
  scale_x_continuous(breaks = seq(1, 7))
# only gives the average delay for each day, not the propability. Fix:
flights_dt |>
  mutate(
    weekday = wday(floor_date(dep_time, "day")),
    delayed = dep_delay > 5
  ) |>
  filter(!is.na(delayed)) |>
  group_by(weekday) |>
  summarise(
    n = n(),
    prop_delay = mean(delayed)
  ) |>
  ggplot(aes(x = weekday, y = prop_delay)) +
  geom_line() +
  scale_x_continuous(breaks = seq(1, 7))

# What makes the distribution of diamonds$carat and flights$sched_dep_time similar?
diamonds |>
  ggplot(aes(x = carat)) +
  geom_freqpoly()
flights_dt |>
  mutate(
    minute = minute(sched_dep_time)
  ) |>
  count(minute, name = "n") |>
  ggplot(aes(x = minute, y = n)) +
  geom_line()
# they are similiar in that in both distributions, whole values tend to occur far more often than those that lie in between.

# Confirm our hypothesis that the early departures of flights in minutes 20-30 and 50-60 are caused by scheduled flights that leave early.
# Hint: create a binary variable that tells you whether or not a flight was delayed.
flights_dt |>
  filter(!is.na(dep_delay)) |>
  mutate(
    delayed = dep_delay > 0,
    sched_minute = minute(sched_dep_time),
    group_minute = sched_minute %/% 10 * 10
  ) |>
  group_by(group_minute) |>
  summarise(
    prop_early = mean(dep_delay < 0, na.rm = TRUE)
  ) 
# this table does not confirm the hypothesis...
  
# Explain days(!overnight) and days(overnight) to someone who has just started learning R. What is the key fact you need to know?
# The key fact to know is that if overnight is TRUE, its value is 1, and if it's FALSE, its value is 0.

# Create a vector of dates giving the first day of every month in 2015.
first_day_2015 <- ymd("2015-01-01") + months(0:11)
first_day_2015
# Create a vector of dates giving the first day of every month in the current year.
first_day_current <- floor_date(today(), "year") + months(0:11)
first_day_current

# Write a function that given your birthday (as a date), returns how old you are in years.
birthday <- ymd("2000-10-5")
as.duration(today() - birthday)


# 18 - Missing Values -----------------------------------------------------
library(tidyverse)
library(nycflights13)

# Can you find any relationship between the carrier and the rows that appear to be missing from planes?
flights |>
  filter(!is.na(tailnum)) |>
  group_by(carrier) |>
  distinct(tailnum) |>
  anti_join(planes) |>
  summarise(
    n = n()
  ) |>
  arrange(desc(n))
# there are mainly data missing from the planes of the carriers AA and MQ.

# 19 - Joins --------------------------------------------------------------
library(tidyverse)
library(nycflights13)

# We forgot to draw the relationship between weather and airports in Figure 19.1. What is the relationship and how should it appear in the diagram?
# The relationship is that airports$faa is the same as weather$origin. It should appear as an arrow from faa to origin.

# weather only contains information for the three origin airports in NYC. If it contained weather records for all airports in the USA,
# what additional connection would it make to flights?
# It would make an additional connection to flights$dest.

# The year, month, day, hour, and origin variables almost form a compound key for weather, but there’s one hour that has duplicate observations.
# Can you figure out what’s special about that hour?
weather |>
  count(year, month, day, hour, origin) |>
  filter(n > 1)
# This is the hour in which DST ends.

# We know that some days of the year are special and fewer people than usual fly on them (e.g., Christmas eve and Christmas day).
# How might you represent that data as a data frame? What would be the primary key? How would it connect to the existing data frames?
flights |>
  mutate(holiday = (month == 12 & (day == 24 | day == 25)), .before = year)
# the primary key would be the combination of month & day.

# Find the 48 hours (over the course of the whole year) that have the worst delays.
# Cross-reference it with the weather data. Can you see any patterns?
flights |>
  left_join(weather) |>
  filter(!is.na(dep_delay)) |>
  mutate(
    hour = sched_dep_time %/% 100
    ) |>
  group_by(origin, year, month, day, hour) |>
  summarise(
    mean_delay = mean(dep_delay),
    mean_prec = mean(precip, na.rm = TRUE),
    mean_wind_speed = mean(wind_speed, na.rm = TRUE),
    mean_vis = mean(visib, na.rm = TRUE),
    .groups = "drop"
  ) |>
  slice_max(mean_delay, n =48, with_ties = TRUE) |>
  pivot_longer(
    cols = c(mean_prec, mean_wind_speed, mean_vis),
    names_to = "weather_variables",
    values_to = "weather_values"
  ) |>
  ggplot(aes(x = mean_delay, y = weather_values)) +
  geom_point() +
  geom_smooth() +
  facet_wrap(~weather_variables, scales = "free_y")

# Imagine you’ve found the top 10 most popular destinations using this code:
top_dest <- flights2 |>
  count(dest, sort = TRUE) |>
  head(10)
# How can you find all flights to those destinations?
top_dest |>
  semi_join(flights, join_by(dest))

# Does every departing flight have corresponding weather data for that hour?
flights |>
  anti_join(weather, join_by(hour))
# Yes

# What do the tail numbers that don’t have a matching record in planes have in common? (Hint: one variable explains ~90% of the problems.)
flights |>
  anti_join(planes, join_by(tailnum)) |>
  group_by(carrier) |>
  summarise(n = n()) |>
  arrange(desc(n))
# nearly all of them belong to the carriers MQ and AA

# Add a column to planes that lists every carrier that has flown that plane.
# You might expect that there’s an implicit relationship between plane and airline, because each plane is flown by a single airline.
# Confirm or reject this hypothesis using the tools you’ve learned in previous chapters.
flights |>
  filter(!is.na(tailnum), !is.na(carrier)) |>
  group_by(tailnum) |>
  summarise(
    all_carriers = list(sort(unique(carrier))),
    n_carriers = n_distinct(carrier),
    .groups = "drop"
      ) |>
  filter(n_carriers > 1)
# Hypothesis is rejected, as there are multiple tailnums who are flown by 2 carriers.

# Add the latitude and the longitude of the origin and destination airport to flights. Is it easier to rename the columns before or after the join?
flights_dest <- flights |>
  filter(!is.na(dest), !is.na(origin)) |>
  left_join(airports, join_by(dest == faa)) |>
  select(year:time_hour, lat, lon) |>
  rename(
    dest_lat = lat,
    dest_lon = lon
  )
flights_dest |>
  left_join(airports, join_by(origin == faa)) |>
  select(year:dest_lon, lat, lon) |>
  rename(
    origin_lat = lat,
    origin_lon = lon
  )

# Compute the average delay by destination, then join on the airports data frame so you can show the spatial distribution of delays.
flights |>
  filter(!is.na(arr_delay)) |>
  group_by(dest) |>
  summarise(avg_delay = mean(arr_delay)) |>
  left_join(airports, join_by(dest == faa)) |>
  ggplot(aes(x = lon, y = lat)) +
  borders("state") +
  geom_point(aes(color = avg_delay)) +
  coord_quickmap() +
  coord_cartesian(xlim = c(-130, -60))
  


# What happened on June 13 2013? Draw a map of the delays, and then use Google to cross-reference with the weather.
flights |>
  filter(!is.na(arr_delay)) |>
  filter(month == 6 & day == 13) |>
  group_by(dest) |>
  summarise(avg_delay = mean(arr_delay)) |>
  left_join(airports, join_by(dest == faa)) |>
  ggplot(aes(x = lon, y = lat)) +
  borders("state") +
  geom_point(aes(size = avg_delay), alpha = 0.5) +
  coord_quickmap() +
  coord_cartesian(xlim = c(-130, -60))
# there were tornadoes in the southeastern US


# 20 - Spreadsheets -------------------------------------------------------
library(readxl)
library(tidyverse)
library(writexl)

# In an Excel file, create the following dataset and save it as survey.xlsx.
# Then, read it into R, with survey_id as a character variable and n_pets as a numerical variable.
survey <- read_excel("data/survey.xlsx",
           col_types = "text",
           na = "N/A"
           ) |>
  mutate(
    n_pets = if_else(n_pets == "two", "2", n_pets),
    n_pets = parse_number(n_pets)
  )

# In another Excel file, create the following dataset and save it as roster.xlsx. Then, read it into R.
roster <- read_excel("data/roster.xlsx") |>
  fill(everything())

# In a new Excel file, create the following dataset and save it as sales.xlsx.
# a. Read sales.xlsx in and save as sales.
sales <- read_excel("data/sales.xlsx",
              col_names = c("id", "n"),
              range = "A5:B13"
  )

# b. Modify sales further to get it into the following tidy format with three columns (brand, id, and n) and 7 rows of data.
# Note that id and n are numeric, brand is a character variable.
sales <- sales |>
  mutate(
    brand = ifelse(grepl("Brand", id), id, NA)
  ) |>
  fill(brand) |>
  filter(!grepl("Brand", id)) |>
  mutate(
    id = parse_number(id),
    n = parse_number(n)
  )

# In Chapter 7 you learned about the janitor::clean_names() function to turn column names into snake case.
# Read the students.xlsx file that we introduced earlier in this section and use this function to “clean” the column names.
students <- read_excel("data/students.xlsx") |>
  janitor::clean_names()

# What happens if you try to read in a file with .xlsx extension with read_xls()?
read_xls("data/sales.xlsx")
# Error: unable to open file

# 21 - Databases ----------------------------------------------------------
library(DBI)
library(dbplyr)
library(tidyverse)

db <- dbConnect(duckdb::duckdb(), dbdir = "duckdb")


# 22 - Arrow --------------------------------------------------------------
library(tidyverse)
library(arrow)
library(dbplyr, warn.conflicts = FALSE)
library(duckdb)

# download dataset
dir.create("data", showWarnings = FALSE)
curl::multi_download(
  "https://r4ds.s3.us-west-2.amazonaws.com/seattle-library-checkouts.csv",
  "data/seattle-library-checkouts.csv",
  resume = TRUE
)

# open dataset as .csv
seattle_csv <- open_dataset(
  sources = "data/seattle-library-checkouts.csv", 
  col_types = schema(ISBN = string()),
  format = "csv"
)

# Parquet file path
pq_path <- "data/seattle-library-checkouts"

# format dataset as parquet
seattle_csv |>
  group_by(CheckoutYear) |>
  write_dataset(path = pq_path, format = "parquet")

# open parquet dataset
seattle_pq <- open_dataset(pq_path)



# Figure out the most popular book each year.
pop_book <- seattle_pq |>
  

pop_book |> collect()

# Which author has the most books in the Seattle library system?
most_books <- seattle_pq |>
  filter(!is.na(Creator), MaterialType == "BOOK") |>
  group_by(Creator) |>
  summarise(n_books = n_distinct())

most_books |> collect()

# How has checkouts of books vs ebooks changed over the last 10 years?
ebooks <- seattle_pq |>
  filter(MaterialType == "BOOK" | MaterialType == "EBOOK", CheckoutYear >= 2012) |>
  group_by(CheckoutYear, MaterialType) |>
  summarise(n_checkouts = n())
  
ebooks |> collect() |>
  ggplot(aes(x = CheckoutYear, y = n_checkouts)) +
  geom_line() +
  geom_point()
  

# 23 - Hierarchical Data --------------------------------------------------
library(tidyverse)
library(repurrrsive)
library(jsonlite)

df1 <- tribble(
  ~x, ~y,
  1, list(a = 11, b = 12),
  2, list(a = 21, b = 22),
  3, list(a = 31, b = 32),
)

df2 <- tribble(
  ~x, ~y,
  1, list(11, 12, 13),
  2, list(21),
  3, list(31, 32),
)

df3 <- tribble(
  ~x, ~y, ~z,
  "a", list("y-a-1", "y-a-2"), list("z-a-1", "z-a-2"),
  "b", list("y-b-1", "y-b-2", "y-b-3"), list("z-b-1", "z-b-2", "z-b-3")
)

# What happens when you use unnest_wider() with unnamed list-columns like df2? What argument is now necessary? What happens to missing values?
df2 |>
  unnest_wider()


# What happens when you use unnest_longer() with named list-columns like df1? What additional information do you get in the output?
# How can you suppress that extra detail?
df1 |>
  unnest_longer()

# From time-to-time you encounter data frames with multiple list-columns with aligned values. For example, in the following data frame,
# the values of y and z are aligned (i.e. y and z will always have the same length within a row, and the first value of y corresponds
# to the first value of z). What happens if you apply two unnest_longer() calls to this data frame? How can you preserve the relationship
# between x and y? (Hint: carefully read the docs).
df3 |>
  
  



# 24 - Web Scraping -------------------------------------------------------


# 25 - Functions ----------------------------------------------------------


# 26 - Iteration ----------------------------------------------------------


# 27 - A Field Guide to Base R --------------------------------------------


# 28 - Quarto -------------------------------------------------------------


# 29 - Quarto Formats -----------------------------------------------------


