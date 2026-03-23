#clean carcass data workflow for:
# A comparison of field and forensic methods for identifying cat predation events during wildlife translocations
# Ned L. Ryan-Schofield, Hannah L. Bannister, Katherine E. Moseby
#Australian mammalogy 2024

#load packages
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggpubr)
library(BSDA)

#set working directory
setwd("~/University/2020/Masters/carcass data/carcass data revised 20.3.23/revised_analysis_4.4.23")

#read in carcass and radiotracking datasets
data <- read.csv("~/University/2020/Masters/carcass data/carcass data revised 20.3.23/revised_analysis_4.4.23/carcass data revised 4.4.23.csv")
dens <- read.csv("~/University/2020/Masters/carcass data/carcass data revised 20.3.23/revised_analysis_4.4.23/all_dens_31.3.23.csv")

#read in GPS datasets
possum.gps <- read.csv("~/University/2020/Masters/carcass data/carcass data revised 20.3.23/GPS.data/possum.GPS.collated.csv")
bettong.gps <- read.csv("~/University/2020/Masters/carcass data/carcass data revised 20.3.23/GPS.data/bettong.gps.collated.csv")


### ------------------------------- evidence of predation ------------------------------------- ###

#get category numbers for "evidence of predation table"
data %>%
  group_by(species, predation.cs) %>%
  summarise(n = n(),
            DNA = sum(DNA.evidence),
            autopsy = sum(autopsy),
            cat.sighted = sum(cat.sighted),
            bitemarks = sum(bitemarks),
            cat.sign = sum(cat.sign))



### ------------------------- Feeding habits of cats ----------------------------------------- ###

#get category numbers for "carcass characteristics" table (ignore NA's)
data %>%
  group_by(species) %>%
  summarise(n = n(),
            whole = sum(carcass.whole, na.rm = T),
            joined = sum(carcass.joined, na.rm = T),
            dispersed = sum(carcass.dispersed, na.rm = T),
            vhf.only = sum(vhf.only, na.rm = T),
            hindquarters.left = sum(hindquarters.left, na.rm = T),
            snout.only = sum(snout.only, na.rm = T),
            carcass.bones = sum(carcass.bones, na.rm = T),
            pulled.fur = sum(pulled.fur, na.rm = T),
            other = sum(other, na.rm = T),
            #get category numbers for scavenging and caching
            scavenged.BOP = sum(scavenged.BOP, na.rm = T),
            cached.sticks = sum(cached.sticks, na.rm = T),
            cached.down.burrow = sum(cached.down.burrow, na.rm = T),
            cached.log = sum(cached.log, na.rm = T)
  )

#fisher exact test of differences between species for carcass.whole
fisher.test(data.frame(
  "whole" = c(4, 3, 2, 2),
  "consumed" = c(13-4, 47-3, 12-2, 20-2),
  row.names = c("bilby", "bettong", "possum", "quoll"),
  stringsAsFactors = FALSE)
)

#test whether bettongs more likely to be joined than other species
fisher.test(data.frame(
  "joined" = c(24, 7),
  "not joined" = c(47-24, 45-7),
  row.names = c("bettong", "other"),
  stringsAsFactors = FALSE)
)

#test whether bettong skull/snout less likely to be eaten than other species
fisher.test(data.frame(
  "eaten" = c(0, 8),
  "not eaten" = c(47-0, 45-8),
  row.names = c("bettong", "other"),
  stringsAsFactors = FALSE)
)

#test whether bilbies hindquarters left unconsumed more than other species
fisher.test(data.frame(
  "hind.eaten" = c(5, 4),
  "hind.not.eaten" = c(13-5, 79-4),
  row.names = c("bilby", "other"),
  stringsAsFactors = FALSE)
)

#test whether any difference between species in number of animals not found (vhf only)
fisher.test(data.frame(
  "vhf.only" = c(0, 10, 2, 6),
  "consumed" = c(13-0, 47-10, 12-2, 20-6),
  row.names = c("bilby", "bettong", "possum", "quoll"),
  stringsAsFactors = FALSE)
)


#make figure for "frequency of fleshy bodyparts eaten by feral cats"
ggbarplot(data = data %>%
            group_by(species) %>% #wrangle data into correct form for plotting
            summarise(
              n = n(),
              foreleg = sum(foreleg),
              hindleg = sum(hindleg),
              back = sum(back),
              neck = sum(neck),
              organs = sum(organs)
            ) %>% 
            mutate(neck = neck/n *100) %>% 
            mutate(back = back/n *100) %>% 
            mutate(foreleg = foreleg/n *100) %>% 
            mutate(hindleg = hindleg/n *100) %>% 
            mutate(organs = organs/n *100) %>% 
            subset(select = -c(n)) %>%
            gather(bodypart, percent, foreleg:organs),
          x = "species", 
          y = "percent", 
          fill = "bodypart",
          color = "bodypart",
          palette = "jco",
          position = position_dodge(0.76),
          xlab = "Species",
          ylab = "Percent eaten",
          legend.title = "Bodypart"
)

#test whether any differences between species for meat from carcass consumed
#bettongs
fisher.test(data.frame(
  "eaten" = c(42, 40, 41, 42, 42),
  "not.eaten" = c(47-42, 47-40, 47-41, 47-42, 47-42),
  row.names = c("foreleg", "hindleg", "back", "neck", "organs"),
  stringsAsFactors = FALSE)
)

#bilbies
fisher.test(data.frame(
  "eaten" = c(8, 3, 8, 9, 7),
  "not.eaten" = c(13-8, 13-3, 13-8, 13-9, 13-7),
  row.names = c("foreleg", "hindleg", "back", "neck", "organs"),
  stringsAsFactors = FALSE)
)

#possums
fisher.test(data.frame(
  "eaten" = c(10, 10, 10, 10, 11),
  "not.eaten" = c(12-10, 12-10, 12-10, 12-10, 12-11),
  row.names = c("foreleg", "hindleg", "back", "neck", "organs"),
  stringsAsFactors = FALSE)
)

#quolls
fisher.test(data.frame(
  "eaten" = c(16, 14, 17, 17, 17),
  "not.eaten" = c(20-16, 20-14, 20-17, 20-17, 20-17),
  row.names = c("foreleg", "hindleg", "back", "neck", "organs"),
  stringsAsFactors = FALSE)
)


### ------------------ microhabitat of carcass locations ---------------------------- ###

#make figure for microhabitat at kill site
ggbarplot(data = data %>% 
            filter(microhabitat != 'scavenged' & microhabitat != '') %>%
            group_by(species, microhabitat) %>%
            summarise(n = n()),
          x = "species", 
          y = "n", 
          fill = "microhabitat",
          color = "microhabitat",
          palette = "jco",
          legend.title = "Microhabitat",
          xlab = "Species",
          ylab = "Proportion",
          position = position_fill()
)


#compare frequency found in open between species
fisher.test(data.frame(
  "in.open" = c(16, 1, 3, 7),
  "other" = c(40-16, 8-1, 11-3, 20-7),
  row.names = c("bettong", "bilby", "possum", "quoll"),
  stringsAsFactors = FALSE)
)

#compare frequency found beneath vegetation between species
fisher.test(data.frame(
  "beneath.veg" = c(19, 7, 5, 7),
  "other" = c(40-19, 8-7, 11-6, 20-7),
  row.names = c("bettong", "bilby", "possum", "quoll"),
  stringsAsFactors = FALSE)
)



### ----------------- macrohabitat of kill sites compared to diurnal shelter sites ------------------------- ###

#make figure for differences in macrohabitat between death site and all den sites
ggbarplot(data = bind_rows(data %>%
                             filter(species != 'bilby') %>%
                             select(c("id_no", "species", "macrohabitat.died", "macrohabitat.last.den")) %>%
                             rename("Carcass found" = macrohabitat.died) %>%
                             rename(last.den = macrohabitat.last.den) %>%
                             gather("Carcass found", last.den, -c(id_no, species)) %>%
                             rename(location.type = "Carcass found") %>%
                             rename(macrohabitat = last.den),
                           dens %>%
                             select(c("id_no", "species", "macrohabitat")) %>%
                             mutate(location.type = "Diurnal shelter")) %>%
            group_by(species, macrohabitat, location.type) %>%
            summarise(n = n()) %>%
            filter(macrohabitat != "" & location.type != "last.den") %>%
            mutate(macrohabitat = factor(macrohabitat, levels = c("creekline", "dune", "dune edge", "sandplain", "swale", "callitris woodland", "E. camaldulensis creekline", "eucalypt woodland", "mallee woodland", "mixed woodland"))),
          x = "location.type", 
          y = "n",
          color = "macrohabitat",
          fill = "macrohabitat",
          palette = "jco",
          position = position_fill(),
          facet.by = "species",
          xlab = "",
          ylab = "Percent",
          legend.title = "Macrohabitat"
)

#get mean, sd, & sum of diurnal shelter site macrohabitat records for each species
dens %>%
  select(c("id_no", "species", "macrohabitat")) %>%
  mutate(location.type = "old.den") %>%
  filter(macrohabitat != "") %>%
  group_by(id_no, species) %>%
  summarise(n = n()) %>%
  group_by(species) %>%
  summarise(mean = mean(n),
            sd = sd(n),
            sum = sum(n))

#total diurnal shelter sites
299 + 430 + 57


#get number of rows by macrohabitat and species
bind_rows(data %>%
            filter(species != 'bilby') %>%
            select(c("id_no", "species", "macrohabitat.died", "macrohabitat.last.den")) %>%
            rename(dead = macrohabitat.died) %>%
            rename(last.den = macrohabitat.last.den) %>%
            gather(dead, last.den, -c(id_no, species)) %>%
            rename(location.type = dead) %>%
            rename(macrohabitat = last.den),
          dens %>%
            select(c("id_no", "species", "macrohabitat")) %>%
            mutate(location.type = "old.den")) %>%
  filter(location.type != "last.den") %>%
  group_by(species, location.type, macrohabitat) %>%
  summarise(n = n()) %>%
  print(n=32)

#Bettongs
#fisher test for bettongs on dune edges died vs denned
fisher.test(data.frame(
  "dune.edge" = c(8, 175),
  "not.dune.edge" = c(47-8, 299-175),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)

#bettongs on sandplains died vs denned
fisher.test(data.frame(
  "sandplain" = c(5, 1),
  "not.sandplain" = c(47-5, 299-1),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)

#bettongs on swales died vs denned
fisher.test(data.frame(
  "swale" = c(12, 15),
  "not.swale" = c(47-12, 299-15),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)

#bettongs on dry creeklines died vs denned
fisher.test(data.frame(
  "creekline" = c(7, 26),
  "not.creekline" = c(47-7, 299-26),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)

#bettongs on dunes died vs denned
fisher.test(data.frame(
  "dune" = c(15, 82),
  "not.dune" = c(47-15, 299-82),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)

#possums
#possums in callitris dead vs denned
fisher.test(data.frame(
  "callitris" = c(3, 22),
  "not.callitris" = c(10-3, 430-22),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)


#quolls
#quolls in RRG dead vs denned
fisher.test(data.frame(
  "RRG" = c(5, 6),
  "not.RRG" = c(16-5, 57-6),
  row.names = c("dead", "denned"),
  stringsAsFactors = FALSE)
)

### ------------------distance animals were killed from diurnal shelter sites ----------------------------- ###

#get summary statistics for distances animals were found from diurnal shelter sites
dens %>%
  select(c("id_no", "species", "distance")) %>%
  drop_na() %>%
  group_by(id_no, species) %>%
  summarise(min.dis = min(distance)) %>%
  group_by(species) %>%
  summarise(mean = mean(min.dis),
            sd = sd(min.dis),
            median = median(min.dis),
            IQR = IQR(min.dis),
            n = n())


##reshape data for possums
possum.gps$date.no <- as.numeric(possum.gps$date.no)
possum.shelter <- subset(possum.gps, Activity == "Shelter_site")
possum.gps <- subset(possum.gps, Activity == "GPS_night")
possum.joined <- left_join(possum.gps, possum.shelter, by = "Deployment", copy = T, multiple = "all")

#calculate distance from GPS point to all den sites
possum.joined$distance <- sqrt(((possum.joined$UTM_E.x - possum.joined$UTM_E.y)^2)+((possum.joined$UTM_N.x - possum.joined$UTM_N.y)^2))

#summarise to distance to nearest den site for all GPS points
min.distance.all.possum <- possum.joined %>% 
  group_by(Point.x) %>%
  summarise(min.dis = min(distance),
            species = "possum")

##reshape data for bettongs
bettong.gps <- subset(bettong.gps, First_3_weeks_after_release == 0)
bettong.shelter <- subset(bettong.gps, Fix_type == "Walk in")
bettong.gps <- subset(bettong.gps, Fix_type == "GPS")
bettong.joined <- left_join(bettong.gps, bettong.shelter, by = "id", copy = T, multiple = "all")

#calculate distance from GPS point to den site
bettong.joined$distance <- sqrt(((bettong.joined$x.x - bettong.joined$x.y)^2)+((bettong.joined$y.x - bettong.joined$y.y)^2))

#summarise to distance to nearest den site for all GPS points
min.distance.all.bettong <- bettong.joined %>% 
  group_by(unique.id.x) %>%
  summarise(min.dis = min(distance),
            species = "bettong")

## get data for bettongs and possums distance to kill sites
death.distance <- left_join(dens %>%
                              group_by(id_no, species) %>%
                              summarise(min.dis = min(distance)),
                            data %>% 
                              select(c(1, 51, 55, 56))) %>%
  subset(species != "quoll")


#plot bettong death distane vs GPS distance (all) with ggpubr
colnames(death.distance)[3] <- "distance"
death.distance$group <- "kill site"
min.distance.all.bettong$group <- "GPS locations"
bettongs.death.GPS.combined <- rbind(subset(death.distance, species == "bettong"), min.distance.all.bettong)
gghistogram(bettongs.death.GPS.combined, x = "distance",
            fill = "group",
            color = "group",
            rug = FALSE,
            palette = c("#E7B800", "#00AFBB"),
            binwidth = 20,
            legend.title = "",
            
            xlab = "Distance (m)",
            ylab = "Count")

#plot possum death distane vs GPS distance (all) with ggpubr
min.distance.all.possum$group <- "GPS locations"
possum.death.GPS.combined <- rbind(subset(death.distance, species == "possum"), min.distance.all.possum)
gghistogram(possum.death.GPS.combined, x = "distance",
            fill = "group",
            color = "group",
            rug = FALSE,
            palette = c("#E7B800", "#00AFBB"),
            binwidth = 20,
            legend.title = "",
            
            xlab = "Distance (m)",
            ylab = "Count")


#do kolmogorov-smirnov tests as an alternative to z.tests

#run bettongs, and plot ECDF's
dd.bettongs <- subset(death.distance, species == "bettong")
ks.test(x = min.distance.all.bettong$distance, y = dd.bettongs$min.dis, alternative = "greater") #samples are not from same distribution
# CDF of death sites is not less than CDF of GPS points. i.e. death site distribution closer than distribution of GPS
plot(ecdf(min.distance.all.bettong$distance))
plot(ecdf(dd.bettongs$min.dis))

#run possums and plot ECDF's
dd.possums <- subset(death.distance, species == "possum")
ks.test(x = min.distance.all.possum$distance, y = dd.possums$min.dis, alternative = "less") 
# CDF of death sites is not less than CDF of GPS points. i.e. death site distribution closer than distribution of GPS
plot(ecdf(min.distance.all.possum$distance))
plot(ecdf(dd.possums$min.dis))