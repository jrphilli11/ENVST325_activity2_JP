# Setup ----

# install.packages(c("dplyr", "lubridate"))

library(dplyr)
library(lubridate)

streamH <- read.csv("/cloud/project/activtiy02/stream_gauge.csv")
siteInfo <- read.csv("/cloud/project/activtiy02/site_info.csv")

streamH$dateF <- ymd_hm(streamH$datetime)
streamH$year <- year(streamH$dateF)

peaceH <- streamH %>%
  filter(siteID == 2295637)

fishH <- streamH %>%
  filter(siteID == 2256500)

santafeH <- streamH %>%
  filter(siteID == 2322500)

withlacoocheeH <- streamH %>%
  filter(siteID == 2312000)

plot(peaceH$dateF, peaceH$gheight.ft, type = "b", pch = "19", xlab = "Date", ylab = "Stage Height (ft)")

# In-Class Prompts ----

# Prompt #1

floods <- full_join(streamH, siteInfo, by = "siteID")
# floods <- left_join(streamH, siteInfo, by = "siteID")
# floods <- right_join(streamH, siteInfo, by = "siteID")

height.ave <- floods %>%
  group_by(names) %>%
  summarize(mean.height = mean(gheight.ft))

# Prompt #2

floods$doy <- yday(floods$dateF)

height.day <- floods %>%
  group_by(names, doy) %>%
  summarise(mean.height = mean(gheight.ft))
            
# Prompt #3

flood_stage <- floods %>%
  filter(gheight.ft >= flood.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))

max.cat <- floods %>%
  group_by(names) %>%
  filter(gheight.ft >= major.ft) %>%
  summarise(n.major = n())

# Homework ----

# Question #1

plot(peaceH$dateF, peaceH$gheight.ft, type = "b", pch = "19", main = "Stream Height of Peace River", xlab = "Date", ylab = "Stage Height (ft)")

plot(fishH$dateF, fishH$gheight.ft, type = "b", pch = "15", main = "Stream Height of Fisheating Creek", xlab = "Date", ylab = "Stage Height (ft)")

plot(santafeH$dateF, santafeH$gheight.ft, type = "b", pch = "15", main = "Stream Height of Santa Fe River", xlab = "Date", ylab = "Stage Height (ft)")

plot(withlacoocheeH$dateF, withlacoocheeH$gheight.ft, type = "b", pch = "19", main = "Stream Height of Withlacoochee River", xlab = "Date", ylab = "Stage Height (ft)")

# Question #2

action_stage <- floods %>%
  filter(gheight.ft >= action.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))

# Already made earlier, left for completeness.

# flood_stage <- floods %>%
#   filter(gheight.ft >= flood.ft) %>%
#   group_by(names) %>%
#   summarise(min_date = min(dateF))

moderate_stage <- floods %>%
  filter(gheight.ft >= moderate.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))

major_stage <- floods %>%
  filter(gheight.ft >= major.ft) %>%
  group_by(names) %>%
  summarise(min_date = min(dateF))

# Question #3

ft_above_major <- floods %>%
  filter(gheight.ft >= major.ft) %>%
  group_by(names) %>%
  summarise(
    major.ft = first(major.ft),
    max_height = max(gheight.ft),
    over_max = (max_height - major.ft)
    )

# Question #4



