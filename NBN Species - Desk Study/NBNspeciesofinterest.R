#loading packages
library(tidyverse)
library(readxl)

#loading the full NBN Atlas download (5318 records at 290 locations)
nbn <- read.csv("data.csv", check.names = FALSE, na.strings = c("", "NA"), strip.white = TRUE)

#keeping only accepted records (removes "Unconfirmed - not reviewed" and "Unconfirmed - plausible")
nbn <- subset(nbn, grepl("^Accepted", `Identification verification status`))
nrow(nbn)

#loading the status tabs from the desk study workbook
desk <- "deskstudyspecies.xlsx"
sensitive <- read_excel(desk, "sensitive species")
protected <- read_excel(desk, "protected species", skip = 1)
important <- read_excel(desk, "important to conservation")

#species name without subspecies, so subspecies records still match the species on the lists
nbn$species <- word(nbn$`Scientific name`, 1, 2)
nbn$species[is.na(nbn$species)] <- nbn$`Scientific name`[is.na(nbn$species)]

#removing notes in brackets and joining act and schedule
protected$name <- sub(" \\(only.*\\)$", "", protected$`Current taxon name`)
protected$name <- sub(" \\(otherwise known as .*\\)$", "", protected$name)
protected$status <- paste(protected$`Legislation giving protection`, protected$`Schedule or Annex listing`)

#some protected entries are a whole genus ("Loxia spp") or family ("Vespertilionidae spp" = all bats)
genus.match <- function(name, family, genus) {
  if (name == "Vespertilionidae spp") return(family %in% "Vespertilionidae")
  if (grepl(" spp$", name)) return(genus %in% sub(" spp$", "", name))
  FALSE
}

#one row per taxon 
taxa <- nbn %>%
  group_by(`Scientific name`) %>%
  summarise(species = first(species), common = first(na.omit(`Common name`)),
            group = first(Class), family = first(Family), genus = first(Genus),
            records = n())

#checking each taxon against the three tabs
taxa$sensitive <- taxa$`Scientific name` %in% sensitive$`Scientific Name` | taxa$species %in% sensitive$`Scientific Name`
taxa$sbl <- taxa$`Scientific name` %in% important$`Scientific name` | taxa$species %in% important$`Scientific name`
taxa$legislation <- sapply(seq_len(nrow(taxa)), function(i) {
  hit <- protected$name %in% c(taxa$`Scientific name`[i], taxa$species[i]) |
    sapply(protected$name, genus.match, family = taxa$family[i], genus = taxa$genus[i])
  paste(unique(protected$status[hit]), collapse = "; ")
})

#keeping only taxa on at least one tab
interest <- subset(taxa, sensitive | sbl | legislation != "")
nrow(interest)

#aquatic and coastal species removed
aquatic <- c("Gadus morhua", "Halichoerus grypus", "Lutra lutra", "Phocoena phocoena",
             "Gavia arctica", "Gavia immer", "Gavia stellata",
             "Anser anser", "Mergus serrator", "Anas crecca", "Mareca penelope",
             "Phalacrocorax carbo", "Gulosus aristotelis", "Morus bassanus", "Puffinus puffinus",
             "Larus argentatus", "Larus argentatus argenteus", "Larus canus", "Larus fuscus",
             "Larus marinus", "Chroicocephalus ridibundus", "Rissa tridactyla",
             "Thalasseus sandvicensis", "Uria aalge", "Cepphus grylle", "Alca torda",
             "Tringa totanus", "Charadrius hiaticula", "Arenaria interpres",
             "Numenius arquata", "Haematopus ostralegus", "Numenius phaeopus")
interest <- subset(interest, !`Scientific name` %in% aquatic)

#legal protection = any schedule except WCA Schedule 2 (can be hunted) and Schedule 3 (sale only)
interest$protection <- sapply(strsplit(interest$legislation, "; "), function(x) {
  any(!grepl("Schedule 2$|Schedule 3 \\(Part|not applicable", x) & x != "")
})

#sorting into categories
interest$category <- case_when(
  interest$protection ~ "Legally protected",
  interest$sbl ~ "Scottish Biodiversity List only",
  TRUE ~ "WCA Schedule 3 only")

#summary table of species of interest
summary.nbn <- interest %>%
  filter(category == "Legally protected") %>%
  select(category, group, `Scientific name`, common, legislation, sbl, sensitive,
         records) %>%
  arrange(category, group, desc(records))
count(summary.nbn, category)

#total number of sensitive species and their records
summary.nbn %>% filter(sensitive) %>% summarise(species = n(), records = sum(records))

write.csv(summary.nbn, "nbnspeciesofinterest.csv", row.names = FALSE)
