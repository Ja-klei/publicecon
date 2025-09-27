library(tidyverse)
library(dplyr)
library(tidymodels)
library(lubridate)
library(readr)
library(readxl)
library(knitr)

Data <- read.csv("~/Documents/Uni/Public Economics/Group Project/r/API_NV/API_NV.AGR.TOTL.ZS_DS2_en_csv_v2_1038390.csv", 
                 header=TRUE, 
                 comment.char="#")

NL <- Data %>%
  select(-c(2:44))

NL<- NL %>%
  filter(Country.Name == "Netherlands")

NL <- NL %>% pivot_longer(cols = -Country.Name,
                          names_to = "year",
                          values_to = "GDP") %>%
  mutate(year= as.numeric(sub("X","",year)))

NL <- NL %>% slice(-26)

lastpoint <- NL %>% filter(year == 2024)

NL %>% ggplot(aes(x=year, y= GDP)) +
        geom_smooth(se=FALSE, span = 0.1) +
        labs(title = "Agriculture as % of Value Added",
             x = "Year",
             y= "% of GDP") +
        ylim(0,4) +
        theme_bw() +
        geom_point(data = lastpoint, aes(x = year, y= GDP),
                   shape = 15,
                   color = "red",
                   size = 3) +
geom_text(
  data = lastpoint,
  aes(x = year, y = GDP, label = comma(GDP, accuracy = 0.01)),
  vjust = -0.8,       # vertical offset
  hjust =  0.2,       # horizontal offset
  inherit.aes = FALSE
)
  
  
  
  
  
  
  
  