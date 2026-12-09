##
#### DESCRIPTION ####
##
## Purpose: Data curating script for wp1 Vulnerability Analysis
## Author: Morgane KERDONCUFF
## ORCID: 0000-0003-2223-1857
## github
## Date created: 09/2026
## Project: Att förbereda svenskt jordbruk för en allt mindre tillgång till kemiska insekticider - sårbarhetsanalys och möjliga alternativ
## Project number: O-25-20-074
## Funding: Stiftelsen Lantbruksforskning
## Institution: Swedish University of Agricultural Sciences


#### ECONOMIC RISKS ####

## Packages
library(tidyverse) # R language
library(dplyr) # Formatting
library(janitor) # Data cleaning
library(readxl) # Read xl files
library(purrr) # Merge tables
library(ggplot2) # Graphical representation
library(forcats) # Plot reorder

## Raw data
totyieldton_prodarea <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-jordbruksverket-totyieldtonxprodareaxcrop2021-2025.xlsx")
areaha_prodarea <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-jordbruksverket-areahaxprodareaxcrop2021-2025.xlsx")
nbfarm_prodarea <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-jordbruksverket-nbfarmxprodareaxcrop2021-2025.xlsx")
price <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-jordbruksverket-cropxprice2015-2025.xlsx")

# Data cleaning

## Primary Excel cleaning
# removal two first head rows and meta data
# removal "." and ".." for NAs
# expand county and cropType cells over whole associated cell range

## Crop variable
price <- price |> 
  mutate(cropType = gsub(", kr/100 kg", "", cropType))

## New "year" variable

### Yield
totyieldton <- totyieldton_prodarea |> 
  pivot_longer(
    cols = c(-productionArea, -cropType),
    names_to = "year",
    values_to = "totalYieldTon"
  )

### Area
areaha <- areaha_prodarea |> 
  pivot_longer(
    cols = c(-productionArea, -cropType),
    names_to = "year",
    values_to = "areaHa"
  )

### Farm
nbfarm <- nbfarm_prodarea |> 
  pivot_longer(
    cols = c(-productionArea, -cropType),
    names_to = "year",
    values_to = "numberFarms"
  )

### Price
price <- price |> 
  pivot_longer(
    cols = c(-cropType),
    names_to = "year",
    values_to = "priceKr100Kg"
  )

## Dataset
crop <- purrr::reduce(list(
  totyieldton,
  areaha,
  nbfarm
), dplyr::left_join)

## Rank variables
crop <- crop |> 
  arrange(totyieldton, areaha, nbfarm)

### Crop list
croplist <- unique(crop$cropType)

# Variable distribution

## Line graph

### crop x price
lineplot_price <- price |> 
  ggplot(
    aes(x = year, y = priceKr100Kg, group = cropType)
  ) +
  geom_line()
lineplot_price

## Crop types without farm number & area data
yieldonly <- crop |> 
  group_by(cropType) |> 
  summarise(
    numberFarms = sum(numberFarms, na.rm = TRUE)
  ) |> 
  filter(numberFarms == 0)
unique(yieldonly$cropType)

## Summarise at national-level for 2025
crop_natio <- crop |>
  # selection only common crop types between all variables
  filter(numberFarms > 0) |> 
  # selection only 2025
  filter(year == "2025") |> 
  group_by(cropType) |>
  summarise(
    totalYieldTon = sum(totalYieldTon, na.rm = TRUE),
    areaHa = sum(areaHa, na.rm = TRUE),
    numberFarms = sum(numberFarms, na.rm = TRUE)
  )

## Left-join with crop price for 2025 only
# crop_natio <- full_join(crop_natio, subset(filter(price, year == "2025"), select = -c(year)))

## Barplot
bardistri <- function(data) {
  distriplot <- data |> 
    # mutate(var1 = fct_reorder(var1, desc(var2))) |> 
    ggplot() +
    geom_bar(
      stat = "identity"
    ) +
    theme(
      panel.background = element_blank(),
      panel.grid.major = element_line(colour = "grey"),
      axis.text = element_text(
        angle = 90
      )
    )
  
  distriplot  
}

## Production area level

### cropType x price
barplot_price_2025 <- price |> 
  filter(year == "2025") |> 
  mutate(cropType = fct_reorder(cropType, desc(priceKr100Kg))) |> 
  ggplot(
    aes(x = cropType, y = priceKr100Kg)
  ) +
  geom_bar(
    stat = "identity"
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey"),
    axis.text = element_text(
      angle = 90
    )
  )
barplot_price_2025

### Total yield ton - more crop types than for farm & area
totyieldton_2025 <- totyieldton |> 
  filter(year == "2025") |> 
  group_by(cropType) |>
  summarise(
    totalYieldTon = sum(totalYieldTon, na.rm = TRUE),
  )

plot_totyield_natio <- totyieldton_2025 |> 
  mutate(cropType = fct_reorder(cropType, desc(totalYieldTon))) |> 
  ggplot(
    aes(x = cropType, y = totalYieldTon)
  ) +
  geom_bar(
    stat = "identity"
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey"),
    axis.text = element_text(
      angle = 90
    )
  )
plot_totyield_natio

### Area Ha
plot_area_natio <- crop_natio |> 
  mutate(cropType = fct_reorder(cropType, desc(areaHa))) |> 
  ggplot(
    aes(x = cropType, y = areaHa)
  ) +
  geom_bar(
    stat = "identity"
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey"),
    axis.text = element_text(
      angle = 90
    )
  )
plot_area_natio

### Number farms
plot_nbfarm_natio <- crop_natio |> 
  mutate(cropType = fct_reorder(cropType, desc(numberFarms))) |> 
  ggplot(
    aes(x = cropType, y = numberFarms)
  ) +
  geom_bar(
    stat = "identity"
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey"),
    axis.text = element_text(
      angle = 90
    )
  )
plot_nbfarm_natio

### All grouped
plot_areayieldfarm_natio <- crop_natio |> 
  mutate(
  totalYieldTon = totalYieldTon/10,
  numberFarms = numberFarms*10
  ) |> 
  pivot_longer(
    cols = c(totalYieldTon, areaHa, numberFarms),
    names_to = "variables",
    values_to = "value"
  ) |> 
  mutate(cropType = fct_reorder(cropType, desc(value))) |> 
  ggplot(
    aes(x = cropType, y = value, fill = variables)
  ) +
  geom_bar(
    stat = "identity",
    position = "dodge"
  ) +
  scale_fill_grey() +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey"),
    axis.text = element_text(
      angle = 90
    )
  )
plot_areayieldfarm_natio
ggsave("outputs/exploratory/area+yield+farm.png", plot = get_last_plot(), width = 30, height = 20, units = "cm")
    
## Scatterplot

### farm x area
plot_areaxfarm <- crop_natio |> 
  ggplot(
    aes(x = areaHa, y = numberFarms)
  ) +
  geom_text(
    label = crop_natio$cropType
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey")
  )
plot_areaxfarm
ggsave("outputs/exploratory/areaxfarm.png", plot = get_last_plot(), width = 30, height = 20, units = "cm")

### farm x yield
plot_yieldxfarm <- crop_natio |> 
  ggplot(
    aes(x = totalYieldTon, y = numberFarms)
  ) +
  geom_text(
    label = crop_natio$cropType
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey")
  )
plot_yieldxfarm
ggsave("outputs/exploratory/farmxyield.png", plot = get_last_plot(), width = 30, height = 20, units = "cm")

### yield x area
plot_areaxyield <- crop_natio |> 
  ggplot(
    aes(x = areaHa, y = totalYieldTon)
  ) +
  geom_text(
    label = crop_natio$cropType
  ) +
  theme(
    panel.background = element_blank(),
    panel.grid.major = element_line(colour = "grey")
  )
plot_areaxyield
ggsave("outputs/exploratory/areaxyield.png", plot = get_last_plot(), width = 30, height = 20, units = "cm")


#### PEST RISK ####

## Packages
library(tidyverse) # R language
library(dplyr) # Formatting
library(janitor) # Data cleaning
library(readxl) # Read xl files
library(purrr) # Merge tables
library(ggplot2) # Graphical representation
library(forcats) # Plot reorder

# Pest-crop network

## Network packages
library(igraph) # network graph
library(networkD3) # interactive network
library(vegan) # make cep.names
library(ggpubr) # Function ggarrange for several plots on same file

## Raw data
pestxcrop <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-treatmentpestassociation.xlsx")

## Variables
head(pestxcrop)

## Risk as numerical factor

### Risk categories
unique(pestxcrop$risk)

### New risk class variable
pestxcrop <- pestxcrop |> 
  mutate(risk = replace_na(risk, "not specified")) |> 
  mutate(riskClass = ifelse(
    risk == "low", 3, ifelse(
      risk == "low to moderate", 4, ifelse(
        risk == "moderate", 5, ifelse(
          risk == "moderate to high", 6, ifelse(
            risk == "high", 7, ifelse(
              risk == "quarantine", 1, 2
            )
          )
        )
      )
    )
  ))

## New crop type variable
### List crop types
unique(pestxcrop$host) # oilseed should be oilseed rape
pestxcrop <- pestxcrop |> 
  mutate(host = dplyr::recode(host, "oilseed" = "oilseed rape")) |> 
  mutate(cropType = ifelse(
    host == "grass" | host == "clover", "forage", ifelse(
      host == "pea" | host == "field bean", "pulses", ifelse(
        host == "oilseed rape" | host == "linseed", "oilseed", ifelse(
          host == "wheat" | host == "rye" | host == "triticale" | host == "barley" | host == "oat" | host == "corn", "cereals", host
        )
      )
    )
  ))

### Check dupes
get_dupes(pestxcrop)
pestxcrop <- pestxcrop |> 
  distinct()

##  Pest-cereal network matrix

### Fungixcereals Nodes table
fungixcereals_links <- pestxcrop |> 
  filter(pestType == "fungi" & cropType == "cereals" & riskClass > 4)
fungixcereals_links <- subset(fungixcereals_links, select = c(pest, host))
fungixcereals_links <- fungixcereals_links |> 
  distinct()

### Fungixcereals Incidence matrix
fungixcereals_matrix <- fungixcereals_links |>
  count(host, pest) |>
  mutate_all(~replace_na(., 0))
fungixcereals_matrix <- xtabs(n ~ pest + host, data = fungixcereals_matrix)

### Fungixcereals crop network
fungixcereals_network <- graph_from_biadjacency_matrix(fungixcereals_matrix)
### Node size according to number of links
deg <- degree(fungixcereals_network, mode = "all")
V(fungixcereals_network)$size <- deg*2
### Plot
# png("outputs/exploratory/fungixcereals_network.png", width = 15, height = 15, units = "cm", res = 300)
plot(fungixcereals_network, layout = layout.circle, vertex.color = "lightblue")
# dev.off()

### Pestxcereals Nodes table
pestxcereals_links <- pestxcrop |> 
  filter(pestType != "fungi" & cropType == "cereals" & riskClass > 4)
pestxcereals_links <- subset(pestxcereals_links, select = c(pest, host))
pestxcereals_links <- pestxcereals_links |> 
  distinct()

### Insectxcereals Incidence matrix
pestxcereals_matrix <- pestxcereals_links |>
  count(host, pest) |>
  mutate_all(~replace_na(., 0))
pestxcereals_matrix <- xtabs(n ~ pest + host, data = pestxcereals_matrix)

### Insectxcereals crop network
pestxcereals_network <- graph_from_biadjacency_matrix(pestxcereals_matrix)
### Node size according to number of links
deg <- degree(pestxcereals_network, mode = "all")
V(pestxcereals_network)$size <- deg*2
### Plot
pestxcereals_plot <- plot(pestxcereals_network, layout = layout.circle, vertex.color = "lightgreen")

##  Pest-noncereals network matrix

### Pestxnoncereals Nodes table
pestxnoncereals_links <- pestxcrop |> 
  filter(pestType != "fungi" & cropType != "cereals" & riskClass > 4)
pestxnoncereals_links <- subset(pestxnoncereals_links, select = c(pest, host))
pestxnoncereals_links <- pestxnoncereals_links |> 
  distinct()

### Pestxnoncereals Incidence matrix
pestxnoncereal_matrix <- pestxnoncereals_links |>
  count(host, pest) |>
  mutate_all(~replace_na(., 0))
pestxnoncereal_matrix <- xtabs(n ~ pest + host, data = pestxnoncereal_matrix)

### Pestxnoncereals crop network
pestxnoncereas_network <- graph_from_biadjacency_matrix(pestxnoncereal_matrix)
### Node size according to number of links
deg <- degree(pestxnoncereas_network, mode = "all")
V(pestxnoncereas_network)$size <- deg*2
### Plot
# png("outputs/exploratory/pestxnoncereas_network.png", width = 15, height = 15, units = "cm", res = 300)
plot(pestxnoncereas_network, layout = layout.circle, vertex.color = "lightgrey")
# dev.off()

### Fungixnoncereals Nodes table
fungixnoncereal_links <- pestxcrop |> 
  filter(pestType == "fungi" & cropType != "cereals" & riskClass > 4)
fungixnoncereal_links <- subset(fungixnoncereal_links, select = c(pest, host))
fungixnoncereal_links <- fungixnoncereal_links |> 
  distinct()

### Fungixnoncereals Incidence matrix
fungixnoncereal_matrix <- fungixnoncereal_links |>
  count(host, pest) |>
  mutate_all(~replace_na(., 0))
fungixnoncereal_matrix <- xtabs(n ~ pest + host, data = fungixnoncereal_matrix)

### Fungixnoncereals crop network
fungixnoncereal_network <- graph_from_biadjacency_matrix(fungixnoncereal_matrix)
### Node size according to number of links
deg <- degree(fungixnoncereal_network, mode = "all")
V(fungixnoncereal_network)$size <- deg*2
### Plot
fungixnoncereal_plot <- plot(fungixnoncereal_network, layout = layout.circle, vertex.color = "lightpink")

### Node size according to number of links
#### Node colour according to variable
# colrs <- c("lightgreen", "lightblue")
# colfactor <- pestxcrop |>
#   pivot_longer(
#     cols = c(crop, pest),
#     names_to = "factor",
#     values_to = "species"
#   )
# V(treatmentxpest_network)$color <- c("lightgreen", "lightblue")
# #### Plot
# plot(pestxcrop_network, layout = layout.circle)

# Pest incidence

## API file reading package
library(httr)
library(jsonlite)

## API parameters
url <- "https://api.jordbruksverket.se/rest/povapi/skadegorare"
fran <- "2010-01-01"
till <- "2026-12-31"
params <- list(q = paste(fran, till, sep = ","))


#### TREATMENT RISK ####

## Packages
library(tidyverse) # R language
library(dplyr) # Formatting
library(janitor) # Data cleaning
library(readxl) # Read xl files
library(purrr) # Merge tables
library(ggplot2) # Graphical representation
library(forcats) # Plot reorder
library(lubridate) # Standard date

# Substances threatened by EU regulation

## Data
candidatesub <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-eupesticidedatabase-candidatesubstitutionapproved2026.xlsx")
# expired2028 <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-eupesticidedatabase-expiredapproval2028.xlsx")
approvedse <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-eupesticidedatabase-approvedsweden2026.xlsx")
chemlist_se <- read_excel(path = "data/rawdata/slupesticidefree-wp1va-treatmentpestassociation.xlsx")

## Joined dataset
chemlist_eu <- full_join(candidatesub, approvedse)

## Data cleaning
### Low case variable name
chemlist_eu <- chemlist_eu |> 
  clean_names() |> 
  mutate_if(is.character, tolower)
### Common variable name
names(chemlist_se) <- gsub("treatment", "substance", names(chemlist_se))
### Chemical substances only
unique(chemlist_se$substance)
chemlist_se <- chemlist_se |> 
  filter(
    substance != "none" & 
      substance != "quarantine" & 
      substance != "seed treatment" & 
      substance != "pseudomonas sp strain DSMZ13134" &
      substance != "bacillus amyloliquefaciens str.qst713" &
      substance != "fatty acids unsaturated potassium salts"
  )

## Jordbruksverket chem list
substance_se <- chemlist_se |> 
  group_by(substance) |> 
  summarise()

## Target substances
targetchem <- filter(chemlist_eu, substance %in% substance_se$substance)
targetchem <- left_join(substance_se, targetchem)
targetchem <- subset(targetchem, select = c(substance, expiration_of_approval, candidate_for_substitution, classification_reg_1272_2008))

## Standard date
targetchem$expiration_of_approval <- as.POSIXct(targetchem$expiration_of_approval, format = "%d/%m/%Y")

## Ranking
targetchem <- targetchem |> 
  arrange(candidate_for_substitution, expiration_of_approval, classification_reg_1272_2008)









  