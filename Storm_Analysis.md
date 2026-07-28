---
title: "Health and Economic Impacts of Severe Weather Events in the United States"
author: "Yuchen Liang"
output:
  html_document:
    keep_md: true
---



## Synopsis

This analysis uses the NOAA Storm Database to identify severe weather event types that have had the largest public health and economic impacts in the United States. Public health impact is measured as the combined number of fatalities and injuries reported for each event type. Economic impact is measured as the sum of property damage and crop damage after converting the NOAA damage exponent fields into dollar values. The analysis starts from the raw compressed CSV file supplied for the assignment and performs all data processing inside this R Markdown document. Event names are standardized by trimming extra spaces and converting them to uppercase, but no manual event recoding is applied. The results show that tornadoes dominate the public health burden, while floods and hurricane-related events account for the largest economic losses. These findings are most useful as broad national priorities for emergency planning and risk management rather than as local event-level forecasts.

## Data Processing

The raw data file is a bzip2-compressed CSV file. The following code downloads the file if it is not already present in the working directory, then reads the raw data directly from the compressed file.


``` r
data_file <- "repdata_data_StormData.csv.bz2"
data_url <- "https://d396qusza40orc.cloudfront.net/repdata%2Fdata%2FStormData.csv.bz2"

if (!file.exists(data_file)) {
  download.file(data_url, data_file, method = "curl")
}

storm <- read.csv(bzfile(data_file), stringsAsFactors = FALSE)

dim(storm)
```

```
## [1] 902297     37
```

``` r
names(storm)
```

```
##  [1] "STATE__"    "BGN_DATE"   "BGN_TIME"   "TIME_ZONE"  "COUNTY"    
##  [6] "COUNTYNAME" "STATE"      "EVTYPE"     "BGN_RANGE"  "BGN_AZI"   
## [11] "BGN_LOCATI" "END_DATE"   "END_TIME"   "COUNTY_END" "COUNTYENDN"
## [16] "END_RANGE"  "END_AZI"    "END_LOCATI" "LENGTH"     "WIDTH"     
## [21] "F"          "MAG"        "FATALITIES" "INJURIES"   "PROPDMG"   
## [26] "PROPDMGEXP" "CROPDMG"    "CROPDMGEXP" "WFO"        "STATEOFFIC"
## [31] "ZONENAMES"  "LATITUDE"   "LONGITUDE"  "LATITUDE_E" "LONGITUDE_"
## [36] "REMARKS"    "REFNUM"
```

Only a subset of variables is needed for this analysis: event type, fatalities, injuries, property damage, property damage exponent, crop damage, and crop damage exponent. The event type is standardized to reduce differences caused only by capitalization or leading/trailing spaces.


``` r
library(dplyr)
```

```
## 
## Attaching package: 'dplyr'
```

```
## The following objects are masked from 'package:stats':
## 
##     filter, lag
```

```
## The following objects are masked from 'package:base':
## 
##     intersect, setdiff, setequal, union
```

``` r
library(ggplot2)

storm_selected <- storm %>%
  select(EVTYPE, FATALITIES, INJURIES, PROPDMG, PROPDMGEXP, CROPDMG, CROPDMGEXP) %>%
  mutate(
    event_type = toupper(trimws(EVTYPE)),
    health_impact = FATALITIES + INJURIES
  )

head(storm_selected)
```

```
##    EVTYPE FATALITIES INJURIES PROPDMG PROPDMGEXP CROPDMG CROPDMGEXP event_type
## 1 TORNADO          0       15    25.0          K       0               TORNADO
## 2 TORNADO          0        0     2.5          K       0               TORNADO
## 3 TORNADO          0        2    25.0          K       0               TORNADO
## 4 TORNADO          0        2     2.5          K       0               TORNADO
## 5 TORNADO          0        2     2.5          K       0               TORNADO
## 6 TORNADO          0        6     2.5          K       0               TORNADO
##   health_impact
## 1            15
## 2             0
## 3             2
## 4             2
## 5             2
## 6             6
```

The NOAA database stores damage amounts in two parts: a numeric value and an exponent code. For example, a property damage value of 2.5 with an exponent of `K` means 2.5 thousand dollars. The function below converts common exponent codes into multipliers. The main economic codes are `K`, `M`, and `B`; numeric exponent codes are also handled. Blank, missing, unknown, or symbolic exponent values are treated as a multiplier of 1 because the numeric damage field is already expressed as a dollar amount without an interpretable scale code.


``` r
damage_multiplier <- function(exp_code) {
  code <- toupper(trimws(as.character(exp_code)))
  code[is.na(code)] <- ""
  
  multiplier <- rep(1, length(code))
  multiplier[code == "H"] <- 1e2
  multiplier[code == "K"] <- 1e3
  multiplier[code == "M"] <- 1e6
  multiplier[code == "B"] <- 1e9
  
  numeric_code <- suppressWarnings(as.numeric(code))
  has_numeric_code <- !is.na(numeric_code)
  multiplier[has_numeric_code] <- 10 ^ numeric_code[has_numeric_code]
  
  multiplier
}

storm_processed <- storm_selected %>%
  mutate(
    property_damage = PROPDMG * damage_multiplier(PROPDMGEXP),
    crop_damage = CROPDMG * damage_multiplier(CROPDMGEXP),
    economic_damage = property_damage + crop_damage
  )

summary(storm_processed$economic_damage)
```

```
##     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
## 0.00e+00 0.00e+00 0.00e+00 5.29e+05 1.00e+03 1.15e+11
```

After constructing health and economic impact measures, the data are aggregated by event type. The top event types are then selected for reporting.


``` r
health_by_event <- storm_processed %>%
  group_by(event_type) %>%
  summarise(
    fatalities = sum(FATALITIES, na.rm = TRUE),
    injuries = sum(INJURIES, na.rm = TRUE),
    health_impact = sum(health_impact, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(health_impact))

economic_by_event <- storm_processed %>%
  group_by(event_type) %>%
  summarise(
    property_damage = sum(property_damage, na.rm = TRUE),
    crop_damage = sum(crop_damage, na.rm = TRUE),
    economic_damage = sum(economic_damage, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(economic_damage))

top_health <- head(health_by_event, 10)
top_economic <- head(economic_by_event, 10)

top_health
```

```
## # A tibble: 10 × 4
##    event_type        fatalities injuries health_impact
##    <chr>                  <dbl>    <dbl>         <dbl>
##  1 TORNADO                 5633    91346         96979
##  2 EXCESSIVE HEAT          1903     6525          8428
##  3 TSTM WIND                504     6957          7461
##  4 FLOOD                    470     6789          7259
##  5 LIGHTNING                816     5230          6046
##  6 HEAT                     937     2100          3037
##  7 FLASH FLOOD              978     1777          2755
##  8 ICE STORM                 89     1975          2064
##  9 THUNDERSTORM WIND        133     1488          1621
## 10 WINTER STORM             206     1321          1527
```

``` r
top_economic
```

```
## # A tibble: 10 × 4
##    event_type        property_damage crop_damage economic_damage
##    <chr>                       <dbl>       <dbl>           <dbl>
##  1 FLOOD               144657709807   5661968450   150319678257 
##  2 HURRICANE/TYPHOON    69305840000   2607872800    71913712800 
##  3 TORNADO              56947380676.   414953270    57362333946.
##  4 STORM SURGE          43323536000         5000    43323541000 
##  5 HAIL                 15735267513.  3025954473    18761221986.
##  6 FLASH FLOOD          16822723978.  1421317100    18244041078.
##  7 DROUGHT               1046106000  13972566000    15018672000 
##  8 HURRICANE            11868319010   2741910000    14610229010 
##  9 RIVER FLOOD           5118945500   5029459000    10148404500 
## 10 ICE STORM             3944927860   5022113500     8967041360
```

## Results

### Event types most harmful to population health

Population health impact is measured as fatalities plus injuries. The table below shows the ten event types with the highest combined health impact.


``` r
health_table <- top_health %>%
  mutate(
    fatalities = format(fatalities, big.mark = ","),
    injuries = format(injuries, big.mark = ","),
    health_impact = format(health_impact, big.mark = ",")
  )

knitr::kable(
  health_table,
  col.names = c("Event Type", "Fatalities", "Injuries", "Fatalities + Injuries"),
  caption = "Top 10 severe weather event types by combined fatalities and injuries."
)
```



Table: Top 10 severe weather event types by combined fatalities and injuries.

|Event Type        |Fatalities |Injuries |Fatalities + Injuries |
|:-----------------|:----------|:--------|:---------------------|
|TORNADO           |5,633      |91,346   |96,979                |
|EXCESSIVE HEAT    |1,903      |6,525    |8,428                 |
|TSTM WIND         |504        |6,957    |7,461                 |
|FLOOD             |470        |6,789    |7,259                 |
|LIGHTNING         |816        |5,230    |6,046                 |
|HEAT              |937        |2,100    |3,037                 |
|FLASH FLOOD       |978        |1,777    |2,755                 |
|ICE STORM         |89         |1,975    |2,064                 |
|THUNDERSTORM WIND |133        |1,488    |1,621                 |
|WINTER STORM      |206        |1,321    |1,527                 |


``` r
top_health_plot <- top_health %>%
  mutate(event_type = factor(event_type, levels = rev(event_type)))

ggplot(top_health_plot, aes(x = event_type, y = health_impact)) +
  geom_col(fill = "#3B6EA8") +
  coord_flip() +
  labs(
    title = "Top Weather Events by Population Health Impact",
    x = "Event type",
    y = "Fatalities + injuries"
  ) +
  theme_minimal(base_size = 12)
```

![Figure 1. Tornadoes produce the largest combined number of fatalities and injuries in the NOAA Storm Database, followed by excessive heat and thunderstorm wind.](figure/health-figure-1.png)

Tornadoes are the most harmful event type for population health in this dataset. They account for the largest combined number of fatalities and injuries by a wide margin. From a public management perspective, this indicates that preparedness, warning systems, shelter access, and emergency response planning for tornadoes remain major national priorities.

### Event types with the greatest economic consequences

Economic impact is measured as property damage plus crop damage in dollars. The table below reports the ten event types with the largest total economic losses.


``` r
economic_table <- top_economic %>%
  mutate(
    property_damage_billions = round(property_damage / 1e9, 2),
    crop_damage_billions = round(crop_damage / 1e9, 2),
    economic_damage_billions = round(economic_damage / 1e9, 2)
  ) %>%
  select(event_type, property_damage_billions, crop_damage_billions, economic_damage_billions)

knitr::kable(
  economic_table,
  col.names = c("Event Type", "Property Damage ($B)", "Crop Damage ($B)", "Total Economic Damage ($B)"),
  caption = "Top 10 severe weather event types by combined property and crop damage."
)
```



Table: Top 10 severe weather event types by combined property and crop damage.

|Event Type        | Property Damage ($B)| Crop Damage ($B)| Total Economic Damage ($B)|
|:-----------------|--------------------:|----------------:|--------------------------:|
|FLOOD             |               144.66|             5.66|                     150.32|
|HURRICANE/TYPHOON |                69.31|             2.61|                      71.91|
|TORNADO           |                56.95|             0.41|                      57.36|
|STORM SURGE       |                43.32|             0.00|                      43.32|
|HAIL              |                15.74|             3.03|                      18.76|
|FLASH FLOOD       |                16.82|             1.42|                      18.24|
|DROUGHT           |                 1.05|            13.97|                      15.02|
|HURRICANE         |                11.87|             2.74|                      14.61|
|RIVER FLOOD       |                 5.12|             5.03|                      10.15|
|ICE STORM         |                 3.94|             5.02|                       8.97|


``` r
top_economic_plot <- top_economic %>%
  mutate(
    event_type = factor(event_type, levels = rev(event_type)),
    economic_damage_billions = economic_damage / 1e9
  )

ggplot(top_economic_plot, aes(x = event_type, y = economic_damage_billions)) +
  geom_col(fill = "#B45A2B") +
  coord_flip() +
  labs(
    title = "Top Weather Events by Economic Damage",
    x = "Event type",
    y = "Total property and crop damage, billions of dollars"
  ) +
  theme_minimal(base_size = 12)
```

![Figure 2. Floods produce the greatest total economic damage, with hurricane and storm surge events also appearing among the largest national loss categories.](figure/economic-figure-1.png)

Floods have the greatest economic consequences in the NOAA Storm Database when property and crop damages are combined. Hurricane-related categories and storm surge also represent very large economic risks. For municipal or government managers, these results suggest that infrastructure resilience, floodplain management, drainage systems, and coastal risk planning are central concerns when prioritizing economic-loss prevention.
