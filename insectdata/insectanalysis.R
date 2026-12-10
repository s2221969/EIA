#loading packages
library(tidyverse)   #data management (dplyr, tidyr) and figures (ggplot2)
library(vegan)       #species accumulation curves and Chao2
library(patchwork)   #joins separate plots side by side
set.seed(1234)       #so random permutations give the same results every time

#loading data; blank cells are read as NA
occurrences <- read.csv("insects.csv", na.strings = c("", "NA"))

#eventID is only written on the first row of each sample, so copying it to the rows below
occurrences <- fill(occurrences, eventID)

#checking each taxon name appears only once (no spelling duplicates)
sort(unique(occurrences$scientificName))

#adding plots, methods, habitats (letters at the start of last part of Event ID)
#NS = North plot, SS = South plot; MT = moth trap, SN = sweep net
#habitat codes: AG = acid grassland, B = bracken, BG = bog, H = heath, S = scrub, W = woodland
occurrences$plot    <- ifelse(substr(occurrences$eventID, 1, 2) == "NS", "North", "South")
occurrences$method  <- ifelse(grepl("-MT-", occurrences$eventID), "Moth trap", "Sweep net")
occurrences$habitat <- sub("^([A-Z]+).*", "\\1", sapply(strsplit(occurrences$eventID, "-"), tail, 1))

#keeping samples (list of every sample, the one where nothing was caught)
samples <- distinct(occurrences, eventID, plot, method, habitat)
table(samples$method, samples$plot)   #number of samples per method and plot

#getting rid of samples with no occurrence whic is added back as zeros 
occurrences <- subset(occurrences, occurrenceStatus == "present" & taxonRank != "kingdom")

#methods sweep net and moth trap data are analysed separately because the methods are not comparable
sweep <- subset(occurrences, method == "Sweep net")
moth  <- subset(occurrences, method == "Moth trap")
sweep_samples <- subset(samples, method == "Sweep net")

#taxa were identified to different levels (species, genus, family, order), so richness = number of taxa, not species
sweep.reduced <- sweep %>% group_by(eventID, scientificName) %>%
  summarise(abundance = sum(organismQuantity), .groups = "drop")

#one row per sample, one column per taxon, cells = number of individuals
sweep.abundance <- sweep.reduced %>%
  pivot_wider(names_from = scientificName, values_from = abundance, values_fill = 0)
sweep.abundance <- as.data.frame(sweep.abundance)
row.names(sweep.abundance) <- sweep.abundance$eventID
sweep.abundance <- sweep.abundance[, -1]

#adding back empty sample as a row of zeros so it still counts towards sampling effort
missing <- setdiff(sweep_samples$eventID, row.names(sweep.abundance))
if(length(missing)) {
  zeros <- as.data.frame(matrix(0, length(missing), ncol(sweep.abundance), dimnames = list(missing, names(sweep.abundance))))
  sweep.abundance <- rbind(sweep.abundance, zeros)
}

#putting samples in the same order as sweep_samples, and making a presence/absence version (1 = present, 0 = absent)
sweep.abundance <- sweep.abundance[sweep_samples$eventID, ]
sweep.presence <- (sweep.abundance > 0) * 1

north <- sweep_samples$plot == "North"
south <- sweep_samples$plot == "South"

#calculating alpha and gamma diversity per plot
#alpha = taxa in one sample, gamma = all taxa found on the whole plot

sweep_samples$alpha     <- rowSums(sweep.presence) #taxa per sample
sweep_samples$abundance <- rowSums(sweep.abundance)  #individuals per sample
sweep_samples$ticks <- sweep.abundance[, "Ixodida"]  #ticks per sample
sweep_samples$abundance_no_ticks <- sweep_samples$abundance - sweep_samples$ticks  #individuals per sample without ticks (ticks are analysed separately)

#summary table for landowner: sampling effort, total taxa, average taxa per sample and total individuals per plot
richness <- data.frame(plot = c("North", "South"),
                       samples = c(sum(north), sum(south)),
                       gamma = c(sum(colSums(sweep.presence[north, ]) > 0), sum(colSums(sweep.presence[south, ]) > 0)),
                       mean_alpha = tapply(sweep_samples$alpha, sweep_samples$plot, mean),
                       individuals = tapply(sweep_samples$abundance, sweep_samples$plot, sum))
richness

#creating csv
write.csv(richness, "richnessbyplot.csv", row.names = FALSE)

#figure: total taxa, mean taxa per sample and total individuals per plot, all excluding ticks (each with its own y axis because the scales differ)
#ticks are shown separately in the tick section 
sweep.presence.no.ticks <- sweep.presence[, colnames(sweep.presence) != "Ixodida"]
sweep_samples$taxa_no_ticks <- rowSums(sweep.presence.no.ticks)   #taxa per sample without ticks

richness.no.ticks <- data.frame(plot = c("North", "South"),
                                gamma = c(sum(colSums(sweep.presence.no.ticks[north, ]) > 0), sum(colSums(sweep.presence.no.ticks[south, ]) > 0)),
                                mean_alpha = tapply(sweep_samples$taxa_no_ticks, sweep_samples$plot, mean),
                                individuals = tapply(sweep_samples$abundance_no_ticks, sweep_samples$plot, sum))
richness.no.ticks

richness.long <- richness.no.ticks %>%
  pivot_longer(-plot, names_to = "measure", values_to = "value") %>%
  mutate(measure = factor(measure, levels = c("gamma", "mean_alpha", "individuals"),
                          labels = c("Total taxa", "Mean taxa per sample", "Total individuals")))

#order of each sweep-net taxon (insects.csv has no order column)
#taxa identified only above order level, or with an unrecognised name, are kept as their own group
order.lookup <- c(
  "Acanthosoma haemorrhoidale" = "Hemiptera", "Aphididae" = "Hemiptera", "Aphrophora alni" = "Hemiptera",
  "Cicadellidae" = "Hemiptera", "Delphacidae" = "Hemiptera", "Euceraphis betulae" = "Hemiptera",
  "Hemiptera" = "Hemiptera", "Miridae" = "Hemiptera", "Nabis ericetorum" = "Hemiptera",
  "Neophilaenus" = "Hemiptera", "Orthotylus ericetorum" = "Hemiptera", "Stygnocoris sabulosus" = "Hemiptera",
  "Chironomidae" = "Diptera", "Culicidae" = "Diptera", "Diptera" = "Diptera", "Mesembrina meridiana" = "Diptera",
  "Psychodidae" = "Diptera", "Scatopse notata" = "Diptera", "Sepsidae" = "Diptera", "Sepsis" = "Diptera",
  "Syrphidae" = "Diptera", "Tipulidae" = "Diptera",
  "Braconidae" = "Hymenoptera", "Formicidae" = "Hymenoptera", "Gelis" = "Hymenoptera", "Hymenoptera" = "Hymenoptera",
  "Chrysomelidae alticini" = "Coleoptera", "Coleoptera" = "Coleoptera", "Lochmaea suturalis" = "Coleoptera",
  "Staphylinidae" = "Coleoptera",
  "Eupithecia centaureata" = "Lepidoptera", "Gymnoscelis rufifasciata" = "Lepidoptera", "Lepidoptera" = "Lepidoptera",
  "Macrothylacia rubi" = "Lepidoptera", "Xestia agathina" = "Lepidoptera",
  "Odiellus spinosus" = "Opiliones", "Opiliones" = "Opiliones", "Paroligolophus agrestis" = "Opiliones",
  "Araneae" = "Araneae", "Neuroptera" = "Neuroptera", "Psocodea" = "Psocodea",
  "Tetranychidae" = "Trombidiformes",
  "Arachnida" = "Arachnida (not to order)", "Collembola" = "Collembola (not to order)",
  "Luctridae" = "Luctridae (unrecognised)")

#taxa on each plot (no ticks) with their order; orders with fewer than 2 taxa on both plots go into "Other"
sweep.taxa <- sweep %>% subset(scientificName != "Ixodida") %>%
  distinct(plot, scientificName) %>% mutate(order = order.lookup[scientificName])
sum(is.na(sweep.taxa$order))   #should be 0: every taxon has an order
order.counts <- sweep.taxa %>% count(plot, order)
big.orders <- order.counts %>% group_by(order) %>% summarise(max = max(n)) %>% subset(max >= 2) %>% pull(order)
order.counts <- order.counts %>% mutate(order = ifelse(order %in% big.orders, order, "Other")) %>%
  group_by(plot, order) %>% summarise(n = sum(n), .groups = "drop")
order.counts   #number of taxa in each order on each plot

#stacking order: largest orders at the bottom, "Other" on top
order.sizes <- order.counts %>% subset(order != "Other") %>% group_by(order) %>% summarise(total = sum(n)) %>% arrange(desc(total))
order.counts$order <- factor(order.counts$order, levels = rev(c(order.sizes$order, "Other")))
order.counts$label <- paste0(order.counts$order, " (", order.counts$n, ")")

#panel 1: total taxa, each bar split into orders
gamma.panel <- ggplot(order.counts, aes(plot, n, fill = plot)) +
  geom_col(width = 0.7, colour = "black") +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5), size = 2.6,
            colour = ifelse(order.counts$plot == "North", "white", "black")) +
  geom_text(data = richness.no.ticks, aes(plot, gamma, label = gamma), inherit.aes = FALSE, vjust = -0.4, size = 3.5) +
  facet_wrap(~ "Total taxa") +   #grey title box on top, like the other panels
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  scale_fill_manual(values = c(North = "grey40", South = "grey80")) +
  labs(x = NULL, y = "Number of taxa") + theme_bw() + theme(legend.position = "none")

#y axis title for the other two panels
y.titles <- c("Mean taxa per sample" = "Taxa per sample", "Total individuals" = "Number of individuals")

#function that makes one panel, with its name as the title on top and its own y axis title
make.panel <- function(m) {
  ggplot(filter(richness.long, measure == m), aes(plot, value, fill = plot)) +
    geom_col(width = 0.6, colour = "black") +
    geom_text(aes(label = round(value, 1)), vjust = -0.4, size = 3.5) +
    facet_wrap(~ measure) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
    scale_fill_manual(values = c(North = "grey40", South = "grey80")) +
    labs(x = NULL, y = y.titles[[m]]) + theme_bw() + theme(legend.position = "none")
}

#total taxa panel is wider so the order labels fit
gamma.panel + make.panel("Mean taxa per sample") + make.panel("Total individuals") + plot_layout(widths = c(1.6, 1, 1))
ggsave("summarybyplot.png", width = 9, height = 5, dpi = 300)

#species accumulation curves, estimate of taxa via Chao2 (excluding ticks)
#shows how many new taxa were found as more samples were added; a curve still rising means more taxa are likely present
accumulation.north <- specaccum(sweep.presence.no.ticks[north, ], method = "random", permutations = 999)
accumulation.south <- specaccum(sweep.presence.no.ticks[south, ], method = "random", permutations = 999)

accumulation <- rbind(data.frame(plot = "North", samples = accumulation.north$sites, richness = accumulation.north$richness, standard.deviation = accumulation.north$sd),
                      data.frame(plot = "South", samples = accumulation.south$sites, richness = accumulation.south$richness, standard.deviation = accumulation.south$sd))

#figure: accumulation curves with 95% intervals (shaded)
ggplot(accumulation, aes(samples, richness, colour = plot, fill = plot)) +
  geom_ribbon(aes(ymin = richness - 1.96*standard.deviation, ymax = richness + 1.96*standard.deviation), alpha = 0.2, colour = NA) +
  geom_line() +
  labs(x = "Number of sweep samples", y = "Cumulative taxa", colour = NULL, fill = NULL) +
  theme_bw()
ggsave("accumulationcurves.png", width = 6, height = 4, dpi = 300)

#Chao2 = estimated total number of taxa on each plot, including ones we missed (based on taxa found in only 1 or 2 samples)
pool.north <- poolaccum(sweep.presence.no.ticks[north, ], permutations = 999)
pool.south <- poolaccum(sweep.presence.no.ticks[south, ], permutations = 999)
sum(is.na(pool.north$chao))    #how many Chao2 values couldnt calculate
sum(is.na(pool.south$chao))

#average Chao2 (and 95% range) for each number of samples
chao.north <- data.frame(samples = pool.north$N,
                         Chao2 = rowMeans(pool.north$chao, na.rm = TRUE),
                         lower = apply(pool.north$chao, 1, quantile, 0.025, na.rm = TRUE),
                         upper = apply(pool.north$chao, 1, quantile, 0.975, na.rm = TRUE))
chao.south <- data.frame(samples = pool.south$N,
                         Chao2 = rowMeans(pool.south$chao, na.rm = TRUE),
                         lower = apply(pool.south$chao, 1, quantile, 0.025, na.rm = TRUE),
                         upper = apply(pool.south$chao, 1, quantile, 0.975, na.rm = TRUE))
#last row = Chao2 with all samples included (value for reporting)
tail(chao.north, 1)
tail(chao.south, 1)

#estimated gamma: proportion of the estimated taxa that the survey actually found 
richness.no.ticks$gamma[1] / tail(chao.north$Chao2, 1)        # North
richness.no.ticks$gamma[2] / tail(chao.south$Chao2, 1)        # South

#comparing North and South per sample with GLMs (null model = no plot difference vs plot model = plots differ)
#taxa per sample (excluding ticks): counts, so Poisson; compared with AIC 
models.alpha <- list(null = glm(taxa_no_ticks ~ 1,    data = sweep_samples, family = poisson()),
                     plot = glm(taxa_no_ticks ~ plot, data = sweep_samples, family = poisson()))
#individuals per sample (excluding ticks): counts are more variable than Poisson allows (overdispersed), so quasipoisson; compared with F-test
models.abundance <- list(null = glm(abundance_no_ticks ~ 1,    data = sweep_samples, family = quasipoisson()),
                         plot = glm(abundance_no_ticks ~ plot, data = sweep_samples, family = quasipoisson()))

#taxa per sample: AIC, deviance R2 (how much variation the model explains) and dispersion (should be close to 1)
AIC(models.alpha$null, models.alpha$plot)
1 - models.alpha$plot$deviance / models.alpha$plot$null.deviance
models.alpha$plot$deviance / models.alpha$plot$df.residual
summary(models.alpha$plot)

#individuals per sample: deviance R2, dispersion and F-test of null vs plot model
1 - models.abundance$plot$deviance / models.abundance$plot$null.deviance
summary(models.abundance$plot)$dispersion
anova(models.abundance$null, models.abundance$plot, test = "F")
summary(models.abundance$plot)

#predictions are on the log scale, so exp() converts them back to numbers of taxa
new.data.alpha <- data.frame(plot = c("North", "South"))
prediction.alpha <- predict(models.alpha$plot, newdata = new.data.alpha, type = "link", se.fit = TRUE)
new.data.alpha$estimate <- exp(prediction.alpha$fit)
new.data.alpha$lower.limit <- exp(prediction.alpha$fit - 1.96 * prediction.alpha$se.fit)
new.data.alpha$upper.limit <- exp(prediction.alpha$fit + 1.96 * prediction.alpha$se.fit)
new.data.alpha

new.data.abundance <- data.frame(plot = c("North", "South"))
prediction.abundance <- predict(models.abundance$plot, newdata = new.data.abundance, type = "link", se.fit = TRUE)
new.data.abundance$estimate <- exp(prediction.abundance$fit)
new.data.abundance$lower.limit <- exp(prediction.abundance$fit - 1.96 * prediction.abundance$se.fit)
new.data.abundance$upper.limit <- exp(prediction.abundance$fit + 1.96 * prediction.abundance$se.fit)
new.data.abundance

#ticks per plot (relevant to landowner for public access, livestock, deer, disease risk)
#ticks could stay on the sweep net between points, so counts could be inflated
ticks <- sweep_samples %>% group_by(plot) %>%
  summarise(samples = n(),
            samples_with_ticks = sum(ticks > 0),
            percent_samples_with_ticks = round(100 * mean(ticks > 0), 1),
            total_ticks = sum(ticks),
            mean_ticks_per_sample = round(mean(ticks), 2),
            max_ticks_in_one_sample = max(ticks))
ticks
write.csv(ticks, "ticksbyplot.csv", row.names = FALSE)

#habitat names and colours (JNCC Phase 1 mapping colours: woodland and scrub = green, acid grassland = orange,
#bracken = terra cotta, dry dwarf shrub heath = yellow ochre, bog = purple)
habitat.names <- c(H = "Heath", BG = "Bog", AG = "Acid grassland", B = "Bracken", S = "Scrub", W = "Woodland")
jncc.colours <- c("Heath" = "#E8C454", "Bog" = "#8B3567", "Acid grassland" = "#D27E5C",
                  "Bracken" = "#DA9E74", "Scrub" = "#7D8F7B", "Woodland" = "#8C9E8C")

#ticks per habitat (which habitats have the most ticks); some habitats have very few samples
ticks.habitat <- sweep_samples %>% group_by(plot, habitat) %>%
  summarise(samples = n(), total_ticks = sum(ticks), mean_ticks_per_sample = round(mean(ticks), 2), .groups = "drop") %>%
  mutate(habitat = factor(habitat.names[habitat], levels = habitat.names))
ticks.habitat
write.csv(ticks.habitat, "ticksbyhabitat.csv", row.names = FALSE)

#figure: mean ticks per sample in each habitat, one panel per plot (n = number of samples per bar)
ggplot(ticks.habitat, aes(habitat, mean_ticks_per_sample, fill = habitat)) +
  geom_col(width = 0.7, colour = "black") +
  geom_text(aes(label = paste0("n=", samples)), vjust = -0.4, size = 3) +
  facet_wrap(~ plot, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  scale_fill_manual(values = jncc.colours) +
  labs(x = NULL, y = "Mean ticks per sample") + theme_bw() + theme(legend.position = "none")
ggsave("ticksbyhabitat.png", width = 8, height = 4, dpi = 300)

#habitat summary (excluding ticks): which habitats support the most taxa and individuals (for deciding which habitats to protect/change)
#too few samples in some habitats for statistics
habitat.table <- sweep_samples %>% group_by(plot, habitat) %>%
  summarise(samples = n(), mean_taxa = mean(taxa_no_ticks), mean_individuals = mean(abundance_no_ticks), .groups = "drop") %>%
  mutate(habitat = factor(habitat.names[habitat], levels = habitat.names))
habitat.table
write.csv(habitat.table, "habitatbyplot.csv", row.names = FALSE)

#figure: mean invertebrate taxa per sample (excluding ticks) in each habitat, one panel per plot, JNCC habitat colours (n = number of samples per bar)
ggplot(habitat.table, aes(habitat, mean_taxa, fill = habitat)) +
  geom_col(width = 0.7, colour = "black") +
  geom_text(aes(label = paste0("n=", samples)), vjust = -0.4, size = 3) +
  facet_wrap(~ plot, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  scale_fill_manual(values = jncc.colours) +
  labs(x = NULL, y = "Mean taxa per sample (excl. ticks)") + theme_bw() + theme(legend.position = "none")
ggsave("habitatbyplot.png", width = 8, height = 4, dpi = 300)

#species list (sweep net + moth trap) with individuals per plot (to check against protected species lists)
species <- occurrences %>% filter(taxonRank == "species") %>%
  group_by(scientificName, plot) %>% summarise(individuals = sum(organismQuantity), .groups = "drop") %>%
  pivot_wider(names_from = plot, values_from = individuals, values_fill = 0)
species
write.csv(species, "specieslistbyplot.csv", row.names = FALSE)
