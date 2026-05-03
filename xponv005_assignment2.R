getwd()

## load data
dta <- readRDS(file = "prec_data.rds")

## load packages

library(data.table)
library(ggplot2)
library(patchwork)


## convert to data.table

dta_t <- as.data.table(x = dta)

## basic inspection

class(x = dta)
class(x = dta_t)
head(x = dta_t)

colnames(x = dta_t)
ncol(x = dta_t)
nrow(x = dta_t)
range(dta_t$DT)
uniqueN(x = dta_t$STATION)
uniqueN(x = dta_t$ELEMENT)
unique(x = dta_t$ELEMENT)
dta_t[, .N, by = ELEMENT]

range(dta_t$VALUE, na.rm = TRUE)
range(dta_t$QUALITY)

#Column ELEMENT appears to only contain 1 unique value, this indicates the dataset only has one type of measurement


#Which variables are natural candidates for x?
# Station for comparing the different locations and DT for comparing trends over time

#Which variables are natural candidates for y?
#Value

#Which variables are suitable for colour, group, facet, linetype, shape, alpha, or size?
#Quality could be good for colour/linetype for making suspicious entries easily noticeable, similarly station if we are only plotting a select few
#group and facet could be used with different time periods (DT) or areas (station)
#shape, alpha and size could be used with VALUE to make extreme events more noticeable or with QUALITY to show unreliable entries

#Which variables should not be mapped directly because they would make the plot unreadable?
#VALUE has a lot of 0 values by nature which can make for eg. direct percipation-time plots unusable, we also have lots of different STATIONS so filtering my be required

## create helper variables

#YEAR
dta_t[, year := year(x = DT)]

#MONTH

dta_t[, month := month(x = DT)]

#VALUE > 0 (it rained)
dta_t[, is_precip := VALUE > 0]

#EVENT RANK
dta_t[, event_rank_bystation := frank(x = -VALUE, ties.method = "min", na.last = "keep"), by = STATION]


#values so pretty they are sus
dta_t[, is_steppy := (VALUE > 0) & (VALUE %% 10 == 0)]


## select stations

# I will select the top 6 stations based on activity and quality. I will do this by creating an indicator value: number of non-zero values for the station * average quality for station * standard deviation for station. I also filter out stations that have significant percentage of missing values. The top 6 highest scores will be selected. The aim is to visualize informative (stations with high precipitation and extreme weather) and reliable (quality) data.

#collecting the metrics
st_metrics <- dta_t[, .(
  precip_days = sum(is_precip, na.rm = TRUE),
  avg_quality = mean(QUALITY, na.rm = TRUE),
  precip_sd   = sd(x = VALUE, na.rm = TRUE),
  valid_records = sum(!is.na(VALUE))
), by = STATION]



max_valid = max(st_metrics$valid_records)

st_metrics <- st_metrics[valid_records  > (0.8 * max_valid)] #makes sure the station has valid records

#checking for any missing values
sum(is.na(st_metrics$precip_sd))


st_metrics[, selection_score := precip_days * avg_quality * precip_sd]

st_metrics

#select top 6
st_sel <- st_metrics[order(-selection_score)][1:6, STATION]

st_sel <- as.character(x = st_sel)

st_sel

#this method filters out some steady or very dry areas that could be useful for some types of analysis however for visual purposes more varying values carry more information

## temporal plots

# PLOT A

p1 <- ggplot(data = dta_t[STATION %in% st_sel], 
             mapping = aes(x = DT, y = VALUE, colour = STATION)) +
  geom_line(linewidth = 0.3) +
  facet_wrap(~STATION, ncol = 2, scales = "free_y") +
  labs(title = "Raw Precipitation Time Series - Plot A",
       subtitle = "Top 6 Stations",
       x = "Time",
       y = "Precipitation (mm)") +
  theme(legend.position = "none")

p1



#overplotting over such a long period of time with many records is a risk, even with just 6 stations as too many things on top of each other can easily obscure specific trends and relevant patterns. This makes it so that more information actually conveys less information. I have used faceting to make sure the trends of each station are visible.

#zeros need to stay visible as we are plotting a continous time period so leaving out no-precipitation records would present misleading information - making it seem like it rained more than it actually did



# PLOT B

dta_month <- dta_t[,.(monthly_total = sum(x = VALUE, na.rm = TRUE)), 
                   by = .(year, month)]

dta_month[, plot_date := as.Date(paste(year, month, "01", sep = "-"))]

p2 <- ggplot(data = dta_month, 
             mapping = aes(x = plot_date, y = monthly_total)) +
  geom_line(linewidth = 0.3) +
            labs(title = "Monthly Precipitation Totals - PLOT B",
                 x = "Year",
                 y = "Total Monthly Precipitation (mm)")
p2

#the monthly aggregation level is appropriate to see long term or recurring trends such as seasons which are linked to precipitation, long-term water availability
#it removes daily / hourly fluctuations such as storms
#we lose information on the intensity and exact time of weather events - a drought with occasional downpours looks the same as light but more regular rain

# PLOT C

p3 <- ggplot(data = dta_t[STATION %in% st_sel], 
             mapping = aes(x = DT, y = VALUE, color = STATION)) +
  geom_line(linewidth = 0.2, alpha = 0.6) +
  geom_point(data = dta_t[STATION %in% st_sel & event_rank_bystation <= 3], 
             size = 2.5) +
  labs(title = "Extreme Events - PLOT C",
       x = "Time", 
       y = "Precipitation (mm)") +
  theme(legend.position = "bottom")
p3

  

# Plot C displays the top values for each of the 6 chosen stations using the previously determined value rank. The top values are highlighted by a dot, and color coded by station so the extremes of the different stations are easily comparable.


## distribution plots

p4 <- ggplot(data = dta_t[STATION %in% st_sel & VALUE > 0], 
             mapping = aes(x = STATION, y = VALUE, fill = STATION)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.3) +
  scale_y_log10() + 
  labs(title = "Distribution of precipitation by Station",
       subtitle = "Zeros excluded, Log10 scale",
       y = "Precipitation (mm, log scale)", x = "Station") +
  theme(legend.position = "bottom") +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))

p4



#This plot compares distributions across the stations, I filtered out zero values as they would make up most of the data. I also applied a log10 scale to make the quartile ranges visible.


#Since I think I'm missing some of the element values, I will be using months to demonstrate the analysis

dta_seasons <- dta_t[STATION %in% st_sel & VALUE > 0 & month %in% c(1, 4, 7, 10)]

p5 <- ggplot(data = dta_seasons, 
             mapping = aes(x = VALUE, fill = as.factor(month), color = as.factor(month))) +
  geom_density(alpha = 0.3) +
 scale_x_log10() +
  labs(title = "Precipitation Density by Month (Jan, Apr, Jul, Oct)",
       x = "Precipitation (mm, log scale)", y = "Density", fill = "Month", color = "Month")

p5

#p5 is a density plot showing the different densities for values across for months on a log10 scale for better visibility. The problem is that density plots smooth out expected values creating the illusion of smooth rain patterns which is not consistent with the data.

## quality plots

#for the first plot I have displayed unlikely 10 divisible measurements by year to make sure they are not a product of a sensor rounding error

p_qual1 <- ggplot(data = dta_t[is_steppy == TRUE], 
                  mapping = aes(x = as.factor(year))) +
  geom_bar(fill = "firebrick", color = "black", linewidth = 0.1) +
  stat_count(geom = "text", aes(label = after_stat(count)), vjust = -0.5, size = 3) +
  labs(title = "Total Count of Suspicious (Non-zero values divisible by 10) Records by Year",
       x = "Year", y = "Number of Suspicious Records")
       
p_qual1


#for the second plot, I am attempting to visualize unlikely jumps in data by the 6 stations over the years. An unlikely jump will be qualified as more than 25mm day-to-day fluctuation

#ordering data for day to day calculations
setorder(dta_t, STATION, DT)

#calculating daily difference
dta_t[, daily_diff := abs(VALUE - shift(VALUE, type = "lag")), by = STATION]

#noting significant jumps
dta_t[, is_unlikely_jump := (daily_diff > 25)]

#saving significant jumps over the select 6 stations
jump_summary <- dta_t[STATION %in% st_sel & is_unlikely_jump == TRUE, .(jump_count = .N), by = .(STATION, year)]

#plotting jumps for the 6 stations over the years
p_qual2 <- ggplot(data = jump_summary, 
                      mapping = aes(x = year, y = jump_count, fill = STATION)) +
  geom_col(color = "black", linewidth = 0.2) +
  facet_wrap(~STATION) +
  labs(title = "consecutive daily observations differing by > 25mm",
       x = "Year", y = "Count of Unlikely Jumps", fill = "Station ID") +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))


p_qual2

#scatterplot of Z flagged values over time, colored by Station 

p_qual3 <- ggplot(data = dta_t[FLAG == "Z"],
                  mapping = aes(x = DT, y = VALUE, color = STATION)) +
  geom_point(size = 2, alpha = 0.6) +
  labs( title = "Scatterplot of Z flagged values over time",
        y = "value",
        x = "time") +
  theme(legend.position = "none",
        axis.text.x = element_text(angle = 45, hjust = 1))
p_qual3



## element comparison plots

#I still only have one single value in all of the ELEMENTS as mentioned above.
#I have attempted to apply the logic of the exercise for the single variable.

el_sel <- "SRA1H"

dta_el <- dta_t[ELEMENT %in% el_sel & STATION %in% st_sel] #selecting the given Element for our 6 stations

p_el1 <- ggplot(data = dta_el[VALUE > 0], 
                     mapping = aes(x = VALUE, fill = STATION)) +
  geom_density(alpha = 0.4, color = "black", linewidth = 0.2) +
  scale_x_log10() + 
  labs(title = "Distribution of element across the 6 stations",
       x = "SRA1H (Log10 Scale)", y = "Density") +
  theme_minimal()

p_el1

#even though we only have one element, we can see that all stations measure it on a very similar scale (the density plot is overlapping) - in case of multiple elements we would seperate based on those instead of the stations

p_el2 <- ggplot(data = dta_el[year == 2023 & month == 6 & DT < as.POSIXct("2023-06-15")], 
                     mapping = aes(x = DT, y = VALUE, color = STATION)) +
  geom_line(linewidth = 0.4) +
  facet_wrap(~STATION, ncol = 2) + 
  labs(title = "Comparison over a 2-week period to identify sensor noise",
       x = "Date", y = "Value") +
  theme_minimal() +
  theme(legend.position = "none", axis.text.x = element_text(angle = 45, hjust = 1))

p_el2

#On this plot we can observe that spikes appear at similar times across stations which is consistent with real weather events rather than sensor noise. This suggests that the data and the element is reliable.

#This element while it behaves similarly for the different stations, it varies significantly in intensity which is also consistent with the nature of weather.

#Based on this visual analysis I would assume the data is trustworthy for further analysis.


##Grammar of Graphics explanation


#p1
#data: from dta_t filtered for the select 6 stations
#mapping: time on x axis  and value on y axis
#geom: line
#stat: default since its plotting the raw values
#facet: 3*2 grid for the stations to prevent overplotting
#scale: no scale was applied
#theme: the legend is hidden since station ids are already visible, the colors provide better contrast while further signaling the different stations

#p3
#data: from dta_t records from the 6 selected stations
#mapping: time for x axis and value for y axis
#geom: geom_line for most data and geom_point for extreme values
#stat: default
#facet: it is not used for better visual comparision
#scale: not adjusted
#theme: the different stations are signaled by different colors improving distinction, the extreme values are highlighted with their size

#p4
#data: non-zero records form dta_t for the 6 stations
#mapping: stations for x axis and value for y axis
#geom: geom_boxplot
#stat: default
#facet: not used
#scale: adjusted with log10 scale so quartiles are actually visible and comparable
#theme: labels are rotated so they don't overlap, colors also signal the different stations

#p_qual1
#data: from dta_t records that have been labeled suspicously round
#mapping: years for x axis and record count for y axis (calculated by geom_bar)
#geom: geom_bar
#stat: stat_count since we are plotting the amount of occourences and it is needed for the labels
#facet: is not used
#scale: not adjusted
#theme: the red looks menacing, exact values are labeled for easier readability

## Faceting and scale decisions

#Transformed versus Untransformed Axis
#for the distribution and density plots I rejected the untransformed axis because no information was visible. For the other plots I did not transform the axis since it could have made the data misleading.

#Color vs linetype mapping
#I applied distinct colors to stations in the plots. This provides immediate visual separation between the categories unlike linetype mapping which can become difficult to read when used to label more than a couple categories.

#Fixed vs. Free scales
#Where applicable I used free scales to allow each stations y-axis to adjust to its own data range. Since this differs from station to station, the fixed scales make smaller fluctuations invisible or hard to read.

## reshape for plotting

#I will be using dcast to compare the top 2 stations and see if there is correlation between their measurments.

st_compare <- st_sel[1:2]
dta_m <- dcast(dta_t[STATION %in% st_compare], 
               DT ~ STATION, 
               value.var = "VALUE",
               fun.aggregate = mean, #in case of duplicate values
               na.rm = TRUE)

p_reshape <- ggplot(data = dta_m, 
                    mapping = aes(x = .data[[st_compare[1]]], y = .data[[st_compare[2]]])) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Comparing measurements between two stations (duplicates averaged)",
       x = paste("Station", st_compare[1]), y = paste("Station", st_compare[2]))

p_reshape

#It was not possible to compare the correlation between 2 stations as all of the stations were in the same column, with dcast it was reshaped to the appropiate format with a separate column for both stations and the timestamp and values for rows.
#This way the ggplot could visualize the values corresponding based on time on the same graph, making correlation visible.
#Without dcast this would require complicated joins and manual creation of dataframes to split data before plotting.


## final multi-panel figure

final_figure <- (p2 + p4) / (p_qual2 + p_reshape) +
  plot_annotation(
    title = "Preciptation & Localized differences and similarities",
    tag_levels = 'A')

final_figure

#figures A provides general information about the total percipation while figures B and C show the distinctions and the reliability of the top 6 stations. Figure D show the relative correlation between 2 stations highlighting the similar trends but varying intensities between the stations.
#the reader should first notice figure A which serves as general context to the following figures and about the stations.
#These figures only display one type of element so any hypothesis about causation or prediction is impossible, it only serves as a very general illustration of precipitation trends and local differences.


## save figures

ggsave(filename = "final_visual_report.png", 
       plot = final_figure, 
       width = 20, 
       height = 10, 
       dpi = 300, 
       bg = "white")

ggsave(filename = "p2_monthly_trends.png", 
       plot = p2, 
       width = 8, 
       height = 6, 
       dpi = 300, 
       bg = "white")

## final conclusions


#Which visualisation was the most informative? 
#Definitely, the final multi panel. Seeing multiple figures beside each other provides additional context and helped me visualize the connection between them / understand the data better.

#Which visualisation was the hardest to design well? 
#The reshape and p3, the reshape because it was really important to properly understand the requirments of the format + I had some error messages about duplicate values. P3 because at first the ranking was backwards and had to be adjusted for the extreme values to actually appear on the peaks.


#Which plotting choices were most important for readability?
#The logarithmic transformations and the faceting, the others are important as well but leaving out these when necessary easily made the visualization completely unreadable.

#What suspicious data problems became visible only after plotting?
#At first I did not filter the stations with the missing value factor so at first I ended up with 5 normal stations and 1 that only had records for the first 2 years.

#Which station looked most unusual?
#Out of the analyzed 6: 0-203-0-41001001001 because it has a dry/empty patch near the end of 2021 and 0-203-0-11640 because it has by far the most extreme values.

#Which ELEMENT looked most trustworthy, and which least trustworthy?
#SRA1H

# Which default ggplot2 choices would have produced a poor or misleading result here?
#fixed scales as the intensity and range of the stations are different and this hides the fluctuations of stations with less precipitation. Overplotting (which i hope I managed to mostly avoid) was something to constantly keep in mind with the amount of data visualized.
  