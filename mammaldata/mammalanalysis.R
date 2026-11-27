#loading packages
library(tidyverse)  

#loading data, latin1 because the file has degree symbols from an older encoding
photos <- read.csv("mammals.csv", na.strings = c("", "NA"), fileEncoding = "latin1")
photos <- subset(photos, !is.na(eventID))   #removing empty rows

#plot from the eventID (NS = North, SS = South) and camera number from the end of the eventID
photos$plot <- ifelse(substr(photos$eventID, 1, 2) == "NS", "North", "South")
photos$camera <- sub(".*-", "Camera", photos$eventID)
photos$ScientificName <- trimws(photos$ScientificName)

#camera effort (camera days) from the Sampling Events sheet of the mammal group's spreadsheet
#North: Camera 1 = 1/2 + 1 + 1 + 1/3, Camera 2 = 1/3 + 1; South: Camera 3 = 1 + 1 + 1/3
effort <- data.frame(plot = c("North", "South"),
                     cameras = c(2, 1),
                     camera_days = c(1/2 + 1 + 1 + 1/3 + 1/3 + 1, 1 + 1 + 1/3))
effort

#independent detections: photos of the same species on the same camera less than 30 minutes apart count as one event
photos$time <- as.POSIXct(paste(photos$eventDate, photos$OccurenceTimeStamp), format = "%d/%m/%y %H:%M:%S")
photos <- photos %>% arrange(camera, ScientificName, time) %>%
  group_by(camera, ScientificName) %>%
  mutate(new_event = c(TRUE, diff(as.numeric(time)) / 60 > 30),   #TRUE if more than 30 min since the last photo of that species
         event_number = cumsum(new_event)) %>%
  ungroup()

#species table: photos, independent events, maximum individuals in one photo, events per camera day on each plot
mammals <- photos %>% group_by(plot, Common.Name, ScientificName) %>%
  summarise(photos = n(),
            independent_events = n_distinct(paste(camera, event_number)),
            max_individuals = max(QuantityIndividuals),
            .groups = "drop") %>%
  left_join(effort, by = "plot") %>%
  mutate(camera_days = round(camera_days, 2),
         events_per_camera_day = round(independent_events / camera_days, 2))
mammals
write.csv(mammals, "mammalsbyplot.csv", row.names = FALSE)

#richness: number of species detected by camera on each plot
mammals %>% group_by(plot) %>% summarise(species = n_distinct(ScientificName))
