#loading packages
library(tidyverse)   

#loading data; blank cells = NA
invertebrates <- read.csv("bogdata.csv", na.strings = c("", "NA"), fileEncoding = "latin1")   #latin1 because the file has degree symbols saved in an older encoding

#removing empty rows and note row at the bottom (with no occurrenceID)
invertebrates <- subset(invertebrates, !is.na(occurrenceID))

#eventID is only written on the first row of each sample, so copying it to the rows below
invertebrates <- fill(invertebrates, eventID)

#fixing spelling and making counts numeric
invertebrates$scientificName[which(invertebrates$scientificName == "Emphermera")] <- "Ephemera"
invertebrates$organismQuantity <- as.numeric(invertebrates$organismQuantity)

#methods pond dipping (bog) and kick sampling (streams) analysed separately because not comparable
invertebrates$method <- ifelse(grepl("-PD-", invertebrates$eventID), "Pond dipping", "Kick sampling")
pond <- subset(invertebrates, method == "Pond dipping" & occurrenceStatus == "present")
kick <- subset(invertebrates, method == "Kick sampling")

#simple richness and abundance for the bog (pond dips only)
dips <- n_distinct(invertebrates$eventID[invertebrates$method == "Pond dipping"])   #number of pond-dip sites
taxa.per.dip <- pond %>% group_by(eventID) %>% summarise(taxa = n_distinct(scientificName))   #taxa in each dip site
pond.summary <- data.frame(dip_sites = dips,
                           total_taxa = n_distinct(pond$scientificName),
                           total_individuals = sum(pond$organismQuantity),
                           mean_taxa_per_dip = round(mean(taxa.per.dip$taxa), 2),
                           min_taxa_per_dip = min(taxa.per.dip$taxa),
                           max_taxa_per_dip = max(taxa.per.dip$taxa))
pond.summary

#dragonfly or damselfly larvae: number of dip sites where at least one was found
odonata.sites <- n_distinct(pond$eventID[pond$scientificName %in% c("Anisoptera", "Zygoptera")])
odonata.sites

#invertebrate table: number of dip sites each taxon was found in, and total individuals
pond.taxa <- pond %>% group_by(scientificName, commonName) %>%
  summarise(dip_sites = n_distinct(eventID), individuals = sum(organismQuantity), .groups = "drop") %>%
  arrange(desc(dip_sites))
pond.taxa
write.csv(pond.taxa, "bogpondtaxa.csv", row.names = FALSE)

#kick samples (streams), reported separately
kick %>% select(eventID, scientificName, commonName, organismQuantity, occurrenceStatus)
