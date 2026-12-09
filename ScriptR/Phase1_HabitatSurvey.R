####Making a relative habitat area###

rm(list = ls())
phase1 <- read.csv("Phase1HabitatSurvey_R.csv")
View(phase1)

levels(phase1$HabitatType)
library(ggplot2)
habitat_order <- c(
  "Neutral grassland (unimproved)",
  "Marshy Grassland",
  "Wet heath/acid grassland mosaic",
  "Dry dwarf shrub heath",
  "Wet dwarf shrub heath",
  "Acid grassland (semi-improved)",
  "Wet modified bog",
  "Woodland",
  "Acid grassland (unimproved)",
  "Dry heath/acid grassland mosaic",
  "Bracken (continuous)")

phase1$HabitatType <- factor(phase1$HabitatType, levels = habitat_order)

ggplot(phase1, aes(x= SamplingArea, y = Area.ha., fill = HabitatType)) +
  geom_bar(position = "fill", stat = "identity") +
  scale_fill_brewer(palette = "BrBG", breaks = sort(unique(as.character(phase1$HabitatType)))) +
  scale_y_continuous(labels = scales::percent, breaks = seq(0,1,0.25)) +
  scale_x_discrete(labels = c("NorthernSlope" = "Northern Slope", "SouthernSlope" = "Southern Slope")) +
  labs(x = NULL, y = "Relative habitat area (%)", fill = "Habitat type") +
  theme_minimal()
  
ggsave("Habitat_composition.png", width = 8, height = 5, units = "in", dpi = 300, bg = "white")

####Baseline Ecological Survey####
## Initially, I intended to present species abundance (i.e. the number of individuals).
## However, this could be misleading because the same individual might be recorded
## multiple times by AudioMoth or camera traps.
## Therefore, I used the aggregate function in RStudio to group species records
## by survey component, specifically vegetation, birds, bats, and insects,
## which contained a relatively large number of species.
## This approach also helps to avoid potential inconsistencies in species identification.

####Bird Data####
birddata <- read.csv("Bird_data.csv")
totalbird <- aggregate(individualCount ~ scientificName, data = birddata, FUN = sum, na.rm = TRUE)

ggplot(birddata, aes(x = reorder(scientificName, individualCount), y = individualCount)) + 
  geom_bar(stat = "identity", fill = "darkslategray4", width = 0.7) + 
  labs(title = "Bird Species in Lochranza, Isle of Arran", x = "Species", y = "Number of Individuals") +
  expand_limits(x = max(birddata$individualCount, na.rm=TRUE) * 1.1) +
  theme_minimal() + coord_flip()
ggsave("birddata.png")

####Bat Data####
batdata <- read.csv("Bat_Data.csv")
totalbat <- aggregate(individualCount ~ scientificName, data = batdata, FUN = sum, na.rm = TRUE)

batdata$scientificName <- stringr::str_squish(
  batdata$scientificName) #cleaning the space after the name

ggplot(batdata, aes(x = reorder(scientificName, individualCount), y = individualCount)) + 
  geom_bar(stat = "identity", fill = "darkslategray4", width = 0.7) + 
  labs(title = "Bat Species in Lochranza, Isle of Arran", x = "Species", y = "Number of Individuals") +
  expand_limits(x = max(batdata$individualCount, na.rm=TRUE) * 1.1) +
  theme_minimal() + coord_flip()
ggsave("batdata.png")

####Insect Data####
insectdata <- read.csv("Insect_data_specieslevelonly.csv")
totalinsect <- aggregate(organismQuantity ~ scientificName, data = insectdata, FUN = sum, na.rm = TRUE)

ggplot(insectdata, aes(x = reorder(scientificName, organismQuantity), y = organismQuantity)) + 
  geom_bar(stat = "identity", fill = "darkslategray4", width = 0.7) + 
  labs(title = "Insect Species in Lochranza, Isle of Arran", x = "Species", y = "Number of Individuals") +
  expand_limits(x = max(insectdata$organismQuantity, na.rm=TRUE) * 1.1) +
  theme_minimal() + coord_flip()
ggsave("insectdata.png")
