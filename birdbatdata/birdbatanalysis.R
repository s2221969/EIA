#loading packages
library(tidyverse)   

#loading data and removing spaces around names
birds <- read.csv("birdbat.csv", na.strings = c("", "NA"), strip.white = TRUE)   

#keeping birds only and removing recordings with no result (occurrenceStatus NA)
birds <- subset(birds, !is.na(eventID) & !grepl("AUBA", eventID) & !is.na(occurrenceStatus))

#point counts have no plot in the eventID, so they are assigned to a plot using the bird group's protocol
#North: N1-N3 morning (149-1, 149-2, 159-4) and evening (159-5, 159-6, 159-7); all other point counts are South
pc.north <- c("BBS-PC-149-1", "BBS-PC-149-2", "BBS-PC-159-4", "BBS-PC-159-5", "BBS-PC-159-6", "BBS-PC-159-7")
birds$column <- ifelse(grepl("-PC-", birds$eventID),
                       ifelse(birds$eventID %in% pc.north, "North point counts", "South point counts"),
                       ifelse(grepl("^NS", birds$eventID), "North AudioMoth", "South AudioMoth"))

#number of recordings/counts per column, counted before removing empty recordings
effort <- birds %>% group_by(column) %>% summarise(n = n_distinct(eventID))

#keeping only species that were detected (occurrenceStatus 1)
birds <- subset(birds, occurrenceStatus == 1 & scientificName != "N/A")

#fixing spelling so the same species is not counted twice
name.fixes <- c("Fringillia coelebs" = "Fringilla coelebs", "Fingillia coelebs" = "Fringilla coelebs",
                "Fingilla coelebs" = "Fringilla coelebs", "Certhia familaris" = "Certhia familiaris",
                "Tachybatus ruficollis" = "Tachybaptus ruficollis", "Corvus modedula" = "Corvus monedula",
                "Coloeus monedula" = "Corvus monedula", "Turdus illiacus" = "Turdus iliacus",
                "Phyloscopus inornatus" = "Phylloscopus inornatus", "Streptopeliadecaocto" = "Streptopelia decaocto")
birds$scientificName <- ifelse(birds$scientificName %in% names(name.fixes),
                               name.fixes[birds$scientificName], birds$scientificName)

#fixing order names (one misspelling, and three birds of prey listed under Passeriformes)
birds$order[birds$order == "Passerformes"] <- "Passeriformes"
birds$order[birds$scientificName %in% c("Accipiter nisus", "Aquila chrysaetos")] <- "Accipitriformes"
birds$order[birds$scientificName == "Falco tinnunculus"] <- "Falconiformes"
birds$family[birds$scientificName %in% c("Corvus monedula", "Coloeus monedula")] <- "Corvidae"

#common names for the landowner
common.names <- c(
  "Erithacus rubecula" = "Robin", "Prunella modularis" = "Dunnock", "Troglodytes troglodytes" = "Wren",
  "Spinus spinus" = "Siskin", "Corvus monedula" = "Jackdaw", "Cyanistes caeruleus" = "Blue tit",
  "Fringilla coelebs" = "Chaffinch", "Periparus ater" = "Coal tit", "Turdus philomelos" = "Song thrush",
  "Aegithalos caudatus" = "Long-tailed tit", "Regulus regulus" = "Goldcrest", "Parus major" = "Great tit",
  "Motacilla cinerea" = "Grey wagtail", "Corvus corone" = "Carrion crow", "Streptopelia decaocto" = "Collared dove",
  "Phylloscopus collybita" = "Chiffchaff", "Alcedo atthis" = "Kingfisher", "Carduelis carduelis" = "Goldfinch",
  "Saxicola rubicola" = "Stonechat", "Certhia familiaris" = "Treecreeper", "Turdus merula" = "Blackbird",
  "Turdus iliacus" = "Redwing", "Phylloscopus inornatus" = "Yellow-browed warbler", "Pyrrhocorax pyrrhocorax" = "Chough",
  "Motacilla alba" = "Pied wagtail", "Pica pica" = "Magpie", "Corvus corax" = "Raven", "Corvus cornix" = "Hooded crow",
  "Corvus frugilegus" = "Rook", "Sylvia atricapilla" = "Blackcap", "Anthus pratensis" = "Meadow pipit",
  "Hirundo rustica" = "Swallow", "Emberiza schoeniclus" = "Reed bunting", "Chloris chloris" = "Greenfinch",
  "Delichon urbicum" = "House martin", "Anthus petrosus" = "Rock pipit", "Linaria cannabina" = "Linnet",
  "Ardea cinerea" = "Grey heron", "Numenius arquata" = "Curlew", "Haematopus ostralegus" = "Oystercatcher",
  "Tachybaptus ruficollis" = "Little grebe", "Accipiter nisus" = "Sparrowhawk", "Falco tinnunculus" = "Kestrel",
  "Aquila chrysaetos" = "Golden eagle", "Columba palumbus" = "Woodpigeon",
  "Corvus corone/corvus cornix" = "Carrion/hooded crow")
birds$species <- common.names[birds$scientificName]

#conservation status from the desk study tabs (sensitive, protected, important to conservation)
#protected = WCA 1981 Schedule 1 
protected <- c("Golden eagle", "Chough", "Kingfisher", "Redwing")
important <- c("Curlew", "Oystercatcher", "Kestrel")
birds$status <- ifelse(birds$species %in% protected, "Protected (WCA 1981 Sch. 1)",
                       ifelse(birds$species %in% important, "Important to conservation", "Not listed"))


#reading bats again because the bird section removed the events
bats <- read.csv("birdbat.csv", na.strings = c("", "NA"), strip.white = TRUE)
bats <- subset(bats, !is.na(eventID) & grepl("AUBA", eventID) & !is.na(occurrenceStatus))

#fixing spelling of bat names
bat.fixes <- c("Plectous auritus" = "Plecotus auritus", "Plectos auritus" = "Plecotus auritus",
               "Plectous austriacus" = "Plecotus austriacus", "Pleoctus austriacus" = "Plecotus austriacus",
               "Pipistellus pipistrellus" = "Pipistrellus pipistrellus", "Myotis natterei" = "Myotis nattereri")
bats$scientificName <- ifelse(bats$scientificName %in% names(bat.fixes), bat.fixes[bats$scientificName], bats$scientificName)
bats$column <- ifelse(grepl("^NS", bats$eventID), "North", "South")

#bat effort (recordings per plot)
bat.effort <- bats %>% group_by(column) %>% summarise(n = n_distinct(eventID))

#common names for all bat species detected (all bats are European protected species)
bat.names <- c("Pipistrellus pipistrellus" = "Common pipistrelle", "Pipistrellus pygmaeus" = "Soprano pipistrelle",
               "Pipistrellus nathusii" = "Nathusius' pipistrelle", "Nyctalus leisleri" = "Leisler's bat",
               "Nyctalus noctula" = "Noctule", "Myotis nattereri" = "Natterer's bat", "Myotis mystacinus" = "Whiskered bat",
               "Myotis daubentonii" = "Daubenton's bat", "Plecotus auritus" = "Brown long-eared bat",
               "Plecotus austriacus" = "Grey long-eared bat", "Eptesicus serotinus" = "Serotine",
               "Barbastella barbastellus" = "Barbastelle", "Myotis alcathoe" = "Alcathoe bat",
               "Myotis brandtii" = "Brandt's bat", "Myotis bechsteinii" = "Bechstein's bat")
bats <- subset(bats, occurrenceStatus == 1)
bats$species <- bat.names[bats$scientificName]

#bats of interest = bats on the desk study important to conservation tab
bats.interest <- c("Common pipistrelle", "Soprano pipistrelle", "Nathusius' pipistrelle", "Daubenton's bat", "Brown long-eared bat")

#AudioMoth and point count birds, both now assigned to a plot
birds.plot <- birds
bird.effort <- effort

#species richness and detections per recording (presence/absence data, so detections are not individuals)
bird.summary <- birds.plot %>% group_by(column) %>%
  summarise(richness = n_distinct(species), detections = n_distinct(paste(eventID, species))) %>%
  left_join(bird.effort, by = "column") %>% mutate(detections = detections / n, group = "Birds")
bat.summary <- bats %>% group_by(column) %>%
  summarise(richness = n_distinct(species), detections = n_distinct(paste(eventID, species))) %>%
  left_join(bat.effort, by = "column") %>% mutate(detections = detections / n, group = "Bats")
summary.long <- bind_rows(bird.summary, bat.summary) %>%
  select(group, column, richness, detections) %>%
  pivot_longer(c(richness, detections), names_to = "metric", values_to = "value") %>%
  mutate(metric = ifelse(metric == "richness", "Species richness", "Species detected per recording"))

#species of interest on each plot, one block per species so they can be named
interest <- bind_rows(
  birds.plot %>% subset(status != "Not listed") %>% distinct(column, species) %>% mutate(group = "Birds"),
  bats %>% subset(species %in% bats.interest) %>% distinct(column, species) %>% mutate(group = "Bats")) %>%
  mutate(value = 1, metric = "Species of interest")
write.csv(bind_rows(summary.long, interest), "summarybirdsbats.csv", row.names = FALSE)

#panel order
panels <- c("Species richness", "Species detected per recording", "Species of interest")
summary.long$metric <- factor(summary.long$metric, levels = panels)
interest$metric <- factor(interest$metric, levels = panels)
summary.long$group <- factor(summary.long$group, levels = c("Birds", "Bats"))
interest$group <- factor(interest$group, levels = c("Birds", "Bats"))

#stacked richness bars: species of interest named, all other species as one grey block
richness.blocks <- bind_rows(
  interest %>% select(group, column, species) %>% mutate(value = 1, type = "interest"),
  summary.long %>% subset(metric == "Species richness") %>% select(group, column, value) %>%
    left_join(interest %>% count(group, column, name = "n.interest"), by = c("group", "column")) %>%
    mutate(value = value - n.interest, species = paste0("Other species (", value, ")"), type = "other") %>%
    select(group, column, species, value, type))
richness.blocks$fill <- ifelse(richness.blocks$type == "other", "Other", richness.blocks$column)
totals <- summary.long %>% subset(metric == "Species richness")

#common names for bird families
family.names <- c("Corvidae" = "Crows", "Fringillidae" = "Finches", "Paridae" = "Tits",
                  "Motacillidae" = "Pipits and wagtails", "Muscicapidae" = "Chats and flycatchers",
                  "Phylloscopidae" = "Leaf warblers", "Turdidae" = "Thrushes", "Hirundinidae" = "Swallows and martins")

#birds: species grouped by family (families with one species in a bar go into "Other families")
#species of interest stay inside their family's block but are coloured and named
bird.species <- birds.plot %>% distinct(column, species, family, status)
family.counts <- bird.species %>% count(column, family, name = "n.family")
bird.species <- left_join(bird.species, family.counts, by = c("column", "family"))
bird.species$group <- ifelse(bird.species$n.family > 1, bird.species$family, "Other families")
bird.species$type <- ifelse(bird.species$status == "Not listed", "other", "interest")

#family labels count every species in the family, including the species of interest
group.totals <- bird.species %>% count(column, group, name = "total")
interest.counts <- bird.species %>% subset(type == "interest") %>% count(column, group, name = "n.interest")
group.totals <- left_join(group.totals, interest.counts, by = c("column", "group"))
group.totals$n.interest[is.na(group.totals$n.interest)] <- 0

#stacking order: "Other families" at the bottom, then families from largest to smallest
group.sizes <- group.totals %>% group_by(group) %>% summarise(total = sum(total)) %>% arrange(desc(total))
group.order <- c("Other families", setdiff(group.sizes$group, "Other families"))

#bar order, with number of recordings/counts under each bar
bird.columns <- c("North AudioMoth", "North point counts", "South AudioMoth", "South point counts")
bird.labels <- paste0(c("North\nAudioMoth", "North\npoint counts", "South\nAudioMoth", "South\npoint counts"),
                      "\n(n = ", effort$n[match(bird.columns, effort$column)], ")")

#position of each family box in each bar (bottom and top on the y axis)
family.boxes <- group.totals %>%
  mutate(x = match(column, bird.columns), group = factor(group, levels = group.order)) %>%
  arrange(x, group) %>% group_by(x) %>%
  mutate(top = cumsum(total), bottom = top - total) %>% ungroup()
family.boxes$label <- paste0(ifelse(family.boxes$group %in% names(family.names), family.names[as.character(family.boxes$group)],
                                    as.character(family.boxes$group)), " (", family.boxes$total, ")")
#family label sits in the grey part of the box, below the species of interest
family.boxes$label.y <- family.boxes$bottom + (family.boxes$total - family.boxes$n.interest) / 2

#species of interest drawn as narrower coloured strips inside the top of their family box
#red = WCA 1981 Schedule 1, yellow = Scottish Biodiversity List only
interest.strips <- bird.species %>% subset(type == "interest") %>% arrange(column, species) %>%
  left_join(family.boxes %>% mutate(group = as.character(group)) %>% select(column, group, top), by = c("column", "group")) %>%
  group_by(column, group) %>% mutate(ymax = top - (row_number() - 1), ymin = ymax - 1) %>% ungroup() %>%
  mutate(x = match(column, bird.columns), plot = ifelse(grepl("North", column), "North", "South"),
         highlight = ifelse(species %in% protected, "Schedule 1", "SBL"))

#total species richness above each bar
bird.totals <- birds.plot %>% group_by(column) %>% summarise(richness = n_distinct(species)) %>%
  mutate(x = match(column, bird.columns))

birds.summary.figure <- ggplot() +
  geom_rect(data = family.boxes, aes(xmin = x - 0.35, xmax = x + 0.35, ymin = bottom, ymax = top),
            fill = "grey85", colour = "grey30", linewidth = 0.5) +
  geom_text(data = family.boxes, aes(x = x, y = label.y, label = label), size = 2.5, colour = "grey20") +
  geom_rect(data = interest.strips, aes(xmin = x - 0.28, xmax = x + 0.28, ymin = ymin + 0.08, ymax = ymax - 0.08, fill = highlight)) +
  geom_text(data = interest.strips, aes(x = x, y = (ymin + ymax) / 2, label = species), size = 2.7, fontface = "bold",
            colour = ifelse(interest.strips$highlight == "Schedule 1", "white", "grey10")) +
  geom_text(data = bird.totals, aes(x = x, y = richness, label = richness), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c("Schedule 1" = "red3", "SBL" = "gold")) +
  scale_x_continuous(breaks = 1:4, labels = bird.labels) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL, y = "Bird species richness") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank())
birds.summary.figure
ggsave("summarybirds.png", birds.summary.figure, width = 9, height = 7, dpi = 300)

#bats: all UK bats are in one family (Vespertilionidae), so bats are grouped by genus instead
#genera with one species on a hillside go into "Other genera"; SBL bats stay inside their genus box
genus.names <- c("Pipistrellus" = "Pipistrelles", "Myotis" = "Myotis bats", "Nyctalus" = "Noctules",
                 "Plecotus" = "Long-eared bats", "Eptesicus" = "Serotines", "Barbastella" = "Barbastelles")
bat.species <- bats %>% distinct(column, species, scientificName)
bat.species$genus <- sub(" .*", "", bat.species$scientificName)
bat.species <- left_join(bat.species, bat.species %>% count(column, genus, name = "n.genus"), by = c("column", "genus"))
bat.species$group <- ifelse(bat.species$n.genus > 1, bat.species$genus, "Other genera")
bat.species$type <- ifelse(bat.species$species %in% bats.interest, "interest", "other")

#genus labels count every species in the genus, including the SBL bats
bat.group.totals <- bat.species %>% count(column, group, name = "total")
bat.interest.counts <- bat.species %>% subset(type == "interest") %>% count(column, group, name = "n.interest")
bat.group.totals <- left_join(bat.group.totals, bat.interest.counts, by = c("column", "group"))
bat.group.totals$n.interest[is.na(bat.group.totals$n.interest)] <- 0

#stacking order: "Other genera" at the bottom, then genera from largest to smallest
bat.group.sizes <- bat.group.totals %>% group_by(group) %>% summarise(total = sum(total)) %>% arrange(desc(total))
bat.group.order <- c("Other genera", setdiff(bat.group.sizes$group, "Other genera"))
bat.columns <- c("North", "South")

#position of each genus box on each hillside
bat.boxes <- bat.group.totals %>%
  mutate(x = match(column, bat.columns), group = factor(group, levels = bat.group.order)) %>%
  arrange(x, group) %>% group_by(x) %>%
  mutate(top = cumsum(total), bottom = top - total) %>% ungroup()
bat.boxes$label <- paste0(ifelse(bat.boxes$group %in% names(genus.names), genus.names[as.character(bat.boxes$group)],
                                 as.character(bat.boxes$group)), " (", bat.boxes$total, ")")
#space for the genus label: the grey part of the box, or a strip at the bottom if every species in the box is an SBL bat
bat.boxes$label.space <- ifelse(bat.boxes$total > bat.boxes$n.interest, bat.boxes$total - bat.boxes$n.interest, 0.8)
bat.boxes$label.y <- bat.boxes$bottom + bat.boxes$label.space / 2

#SBL bats drawn as narrower coloured strips inside the top of their genus box
bat.strips <- bat.species %>% subset(type == "interest") %>% arrange(column, species) %>%
  left_join(bat.boxes %>% mutate(group = as.character(group)) %>% select(column, group, top, bottom, total, n.interest, label.space),
            by = c("column", "group")) %>%
  group_by(column, group) %>%
  mutate(height = ifelse(total > n.interest, 1, (total - label.space) / n.interest),
         ymax = top - (row_number() - 1) * height, ymin = ymax - height) %>% ungroup() %>%
  mutate(x = match(column, bat.columns))

#total bat species above each hillside
bat.totals <- bats %>% group_by(column) %>% summarise(richness = n_distinct(species)) %>% mutate(x = match(column, bat.columns))

bats.summary.figure <- ggplot() +
  geom_rect(data = bat.boxes, aes(xmin = x - 0.35, xmax = x + 0.35, ymin = bottom, ymax = top),
            fill = "grey85", colour = "grey30", linewidth = 0.5) +
  geom_text(data = bat.boxes, aes(x = x, y = label.y, label = label), size = 2.5, colour = "grey20") +
  geom_rect(data = bat.strips, aes(xmin = x - 0.28, xmax = x + 0.28, ymin = ymin + 0.06, ymax = ymax - 0.06), fill = "gold") +
  geom_text(data = bat.strips, aes(x = x, y = (ymin + ymax) / 2, label = species), size = 2.5, colour = "grey10") +
  geom_text(data = bat.totals, aes(x = x, y = richness, label = richness), vjust = -0.4, size = 3.5) +
  scale_x_continuous(breaks = 1:2, labels = paste0(bat.columns, "\n(n = ", bat.effort$n[match(bat.columns, bat.effort$column)], ")")) +
  scale_y_continuous(breaks = seq(0, 16, 2), expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL, y = "Bat species richness") +
  theme_minimal() +
  theme(legend.position = "none", panel.grid.major.x = element_blank(), panel.grid.minor.x = element_blank())
bats.summary.figure
ggsave("summarybats.png", bats.summary.figure, width = 6, height = 7, dpi = 300)
