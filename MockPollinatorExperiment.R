###Mock Pollinator Data Experiment###

#Set working directory
setwd("C:/Users/atlis/Dropbox/Paul R")

#Load packages
library(tidyverse)
library(car) #Anova()
library(emmeans) #confidence intervals 
library(MASS) #negative binomial, glm.nb()
library(bbmle) #AICtab()
library(lme4) #linear and generalized linear mixed effects models; lmer() + glmer() + glmer.nb
library(glmmTMB) #generalized linear mixed effects models; glmmTMB()


#plot theme
practical_theme <- function() {
  theme(panel.grid.major = element_blank(), #remove gridlines
        panel.grid.minor = element_blank(), #remove gridlines
        panel.background = element_blank(), #remove grey background
        panel.border = element_rect(color = "black", fill = NA, linewidth = 1), #include black box around plot
        axis.text.y = element_text(size = 10, color = "black"), #adjust text size and color
        axis.text.x = element_text(size = 10, color = "black"), #adjust text size and color
        strip.background = element_blank())
}

###Project Basics###

#Pollinator morphogroups (from Nick Dorian et al. paper in review: "Evaluating Cultivars for Pollinator Gardens")
#honey bees (Apis mellifera),  
#bumble bees (Bombus spp.)
#small bees and flies
#large bees and wasps
#butterflies and moths
#beetles
#hummingbirds
#unidentified.

#Included three of the 10 plants for my thesis project:
#Swamp milkweed/Asclepias incarnata
#Purple coneflower/Echinaceae purpurea
#Foxglove Beardtongue/Penstemon digitalis


###Building a dataframe with three plant species and 8 pollinator groups

#Seperate by blocks: to get all eight pollinator groups per Plant_ID and block.
#I wanted control over the number of visits per pollinator and for each individual plant
#rnorm() n=5 since 5 individual plants.



##Asclepias incarnata block one###

#Butterflies and moths:

Ascvisitsbutt <- as.integer(rnorm(n = 5, mean = 7, sd = 2))
butterfly <- ("Butterflies and Moths")

Asclepiasblock1butt <- data.frame(butterfly, Ascvisitsbutt)

#Bumblebees:

Ascvisitsbumb <- as.integer(rnorm(n = 5, mean = 3, sd = 1.5))
bumblebee <- ("Bumblebees")

Asclepiasblock1bumb <- data.frame (bumblebee, Ascvisitsbumb)

#Small bees and flies:

Ascvisitssm <- as.integer(rnorm(n = 5, mean = 2, sd = 3))
small <- ("Small Bees and Flies")

Asclepiasblock1sm <- data.frame(small, Ascvisitssm)

#Honey bee:

Ascvisitshon <- as.integer(rnorm(n = 5, mean = 4, sd = 2))
honeybee <- ("Honey Bees")

Asclepiasblock1hon <- data.frame(honeybee, Ascvisitshon)

#Large Bees and Wasps:

Ascvisitslg <- as.integer(rnorm(n = 5, mean = 2, sd = 3))
large <- ("Large Bees and Wasps")

Asclepiasblock1lg <- data.frame(large, Ascvisitslg)

#Beetles:

Ascvisitsbeetle <- as.integer(rnorm(n = 5, mean = 1, sd = 1))
beetles <- ("Beetles")

Asclepiasblock1beetle <- data.frame(beetles, Ascvisitsbeetle)

#hummingbirds:

Ascvisitshum <- as.integer(rnorm(n = 5, mean = 0.5, sd = 1))
hummers <- ("Hummingbirds")

Asclepiasblock1hum <- data.frame(hummers, Ascvisitshum)

#Unidentified:

Ascvisitsuk <- as.integer(rnorm(n = 5, mean = 3, sd = 3))
unidentified <- ("Unidentified")

Asclepiasblock1uk <- data.frame(unidentified, Ascvisitsuk)


#Block One

mergedasc_df <- bind_rows(
  Asclepiasblock1butt %>% rename(Pollinator = butterfly, Visits = Ascvisitsbutt),
  Asclepiasblock1bumb %>% rename(Pollinator = bumblebee, Visits = Ascvisitsbumb),
  Asclepiasblock1sm  %>% rename(Pollinator = small, Visits = Ascvisitssm),
  Asclepiasblock1hon  %>% rename(Pollinator = honeybee, Visits = Ascvisitshon),
  Asclepiasblock1lg %>% rename(Pollinator=large, Visits= Ascvisitslg),
  Asclepiasblock1beetle %>% rename(Pollinator=beetles, Visits=Ascvisitsbeetle),
  Asclepiasblock1hum %>% rename(Pollinator=hummers,Visits=Ascvisitshum),
  Asclepiasblock1uk %>% rename(Pollinator=unidentified,Visits=Ascvisitsuk)
)

view(mergedasc_df)


## Mutate these on:


AscPlant_ID1 <- rep((1:5),times=8)

#Must be times=8 since there are 40 rows and and ID numbers 1-5 need to be repeated. So 5 times 8. 

#Block one

AsclepiasBlockone = mergedasc_df %>% 
  dplyr::mutate(Block = "1") %>% 
  dplyr::mutate(Plant_ID = AscPlant_ID1) %>% 
  dplyr::mutate(Species = "Asclepias incarnata") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

###Asclepias incarnata block 2###

#Butterfly:

Ascvisitsbutt2 <- as.integer(rnorm(n = 5, mean = 6, sd = 2.5))
butterfly2 <- ("Butterflies and Moths")

Asclepiasblock2butt <- data.frame(butterfly2, Ascvisitsbutt2)

#Bumblebee:

Ascvisitsbumb2 <- as.integer(rnorm(n = 5, mean = 2.5, sd =2))
bumblebee2 <- ("Bumblebees")

Asclepiasblock2bumb <- data.frame (bumblebee2, Ascvisitsbumb2)

#Small bees and flies:

Ascvisitssm2 <- as.integer(rnorm(n = 5, mean = 3, sd = 2.5))
small2 <- ("Small Bees and Flies")

Asclepiasblock2sm <- data.frame(small2, Ascvisitssm2)

#Honey bee:

Ascvisitshon2 <- as.integer(rnorm(n = 5, mean = 5, sd = 1))
honeybee2 <- ("Honey Bees")

Asclepiasblock2hon <- data.frame(honeybee2, Ascvisitshon2)

#Large Bees and Wasps:

Ascvisitslg2 <- as.integer(rnorm(n = 5, mean = 3, sd = 1.5))
large2 <- ("Large Bees and Wasps")

Asclepiasblock2lg <- data.frame(large2, Ascvisitslg2)

#Beetles:

Ascvisitsbeetle2 <- as.integer(rnorm(n = 5, mean = 1, sd = 1.5))
beetles2 <- ("Beetles")

Asclepiasblock2beetle <- data.frame(beetles2, Ascvisitsbeetle2)

#hummingbirds:

Ascvisitshum2 <- as.integer(rnorm(n = 5, mean = 1, sd = 0.5))
hummers2 <- ("Hummingbirds")

Asclepiasblock2hum <- data.frame(hummers2, Ascvisitshum2)

#Unidentified:

Ascvisitsuk2 <- as.integer(rnorm(n = 5, mean = 4, sd = 2))
unidentified2 <- ("Unidentified")

Asclepiasblock2uk <- data.frame(unidentified2, Ascvisitsuk2)



#Block Two

mergedasc2_df <- bind_rows(
  Asclepiasblock2butt %>% rename(Pollinator = butterfly2, Visits = Ascvisitsbutt2),
  Asclepiasblock2bumb %>% rename(Pollinator = bumblebee2, Visits = Ascvisitsbumb2),
  Asclepiasblock2sm  %>% rename(Pollinator = small2, Visits = Ascvisitssm2),
  Asclepiasblock2hon  %>% rename(Pollinator = honeybee2, Visits = Ascvisitshon2),
  Asclepiasblock2lg %>% rename(Pollinator=large2, Visits= Ascvisitslg2),
  Asclepiasblock2beetle %>% rename(Pollinator=beetles2, Visits=Ascvisitsbeetle2),
  Asclepiasblock2hum %>% rename(Pollinator=hummers2,Visits=Ascvisitshum2),
  Asclepiasblock2uk %>% rename(Pollinator=unidentified2,Visits=Ascvisitsuk2)
)

view(mergedasc2_df)


## Mutate these on:


AscPlant_ID1 <- rep((1:5),times=8)
#Block two

AsclepiasBlocktwo = mergedasc2_df %>% 
  dplyr::mutate(Block = "2") %>% 
  dplyr::mutate(Plant_ID = AscPlant_ID1) %>% 
  dplyr::mutate(Species = "Asclepias incarnata") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

###Asclepias incarnata block 3###

#Butterfly:

Ascvisitsbutt3 <- as.integer(rnorm(n = 5, mean = 6.5, sd = 2.5))
butterfly3 <- ("Butterflies and Moths")

Asclepiasblock3butt <- data.frame(butterfly3, Ascvisitsbutt3)

#Bumblebee:

Ascvisitsbumb3 <- as.integer(rnorm(n = 5, mean = 3, sd = 2))
bumblebee3 <- ("Bumblebees")

Asclepiasblock3bumb <- data.frame (bumblebee3, Ascvisitsbumb3)


#Small bees and flies:

Ascvisitssm3 <- as.integer(rnorm(n = 5, mean = 2.5, sd = 2))
small3 <- ("Small Bees and Flies")

Asclepiasblock3sm <- data.frame(small3, Ascvisitssm3)

#Honey bee:

Ascvisitshon3 <- as.integer(rnorm(n = 5, mean = 4, sd = 2))
honeybee3 <- ("Honey Bees")

Asclepiasblock3hon <- data.frame(honeybee3, Ascvisitshon3)

#Large Bees and Wasps:

Ascvisitslg3 <- as.integer(rnorm(n = 5, mean = 2, sd = 2))
large3 <- ("Large Bees and Wasps")

Asclepiasblock3lg <- data.frame(large3, Ascvisitslg3)

#Beetles:

Ascvisitsbeetle3 <- as.integer(rnorm(n = 5, mean = 1, sd = 1))
beetles3 <- ("Beetles")

Asclepiasblock3beetle <- data.frame(beetles3,Ascvisitsbeetle3)

#hummingbirds:

Ascvisitshum3 <- as.integer(rnorm(n = 5, mean = 0.5, sd = 1))
hummers3 <- ("Hummingbirds")

Asclepiasblock3hum <- data.frame(hummers3, Ascvisitshum3)

#Unidentified:

Ascvisitsuk3 <- as.integer(rnorm(n = 5, mean = 3.5, sd = 2.5))
unidentified3 <- ("Unidentified")

Asclepiasblock3uk <- data.frame(unidentified3, Ascvisitsuk3)

#Block Three

mergedasc3_df <- bind_rows(
  Asclepiasblock3butt %>% rename(Pollinator = butterfly3, Visits = Ascvisitsbutt3),
  Asclepiasblock3bumb %>% rename(Pollinator = bumblebee3, Visits = Ascvisitsbumb3),
  Asclepiasblock3sm  %>% rename(Pollinator = small3, Visits = Ascvisitssm3),
  Asclepiasblock3hon  %>% rename(Pollinator = honeybee3, Visits = Ascvisitshon3),
  Asclepiasblock3lg %>% rename(Pollinator=large3, Visits= Ascvisitslg3),
  Asclepiasblock3beetle %>% rename(Pollinator=beetles3, Visits=Ascvisitsbeetle3),
  Asclepiasblock3hum %>% rename(Pollinator=hummers3,Visits=Ascvisitshum3),
  Asclepiasblock3uk %>% rename(Pollinator=unidentified3,Visits=Ascvisitsuk3)
)

view(mergedasc3_df)


## Mutate these on:


AscPlant_ID1 <- rep((1:5),times=8)
#Block three

AsclepiasBlockthree = mergedasc3_df %>% 
  dplyr::mutate(Block = "3") %>% 
  dplyr::mutate(Plant_ID = AscPlant_ID1) %>% 
  dplyr::mutate(Species = "Asclepias incarnata") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

#Final Asclepias Dataframe with all three blocks:

Asclepiasdf <- bind_rows(AsclepiasBlockone,AsclepiasBlocktwo,AsclepiasBlockthree)


view(Asclepiasdf)




###Penstemon digitalis block one###

#Butterflies and moths:

Penvisitsbutt <- as.integer(rnorm(n = 5, mean = 2, sd = 1.5))
butterfly <- ("Butterflies and Moths")

Penstemonblock1butt <- data.frame(butterfly, Penvisitsbutt)

#Bumblebees:

Penvisitsbumb <- as.integer(rnorm(n = 5, mean = 7, sd = 2))
bumblebee <- ("Bumblebees")

Penstemonblock1bumb <- data.frame (bumblebee, Penvisitsbumb)

#Small bees and flies:

Penvisitssm <- as.integer(rnorm(n = 5, mean = 3, sd = 1))
small <- ("Small Bees and Flies")

Penstemonblock1sm <- data.frame(small, Penvisitssm)

#Honey bee:

Penvisitshon <- as.integer(rnorm(n = 5, mean = 5, sd = 2))
honeybee <- ("Honey Bees")

Penstemonblock1hon <- data.frame(honeybee, Penvisitshon)

#Large Bees and Wasps:

Penvisitslg <- as.integer(rnorm(n = 5, mean = 3, sd = 2))
large <- ("Large Bees and Wasps")

Penstemonblock1lg <- data.frame(large, Penvisitslg)

#Beetles:

Penvisitsbeetle <- as.integer(rnorm(n = 5, mean = 0, sd = 0))
beetles <- ("Beetles")

Penstemonblock1beetle <- data.frame(beetles, Penvisitsbeetle)

#hummingbirds:

Penvisitshum <- as.integer(rnorm(n = 5, mean = 1.5, sd = 1))
hummers <- ("Hummingbirds")

Penstemonblock1hum <- data.frame(hummers, Penvisitshum)

#Unidentified:

Penvisitsuk <- as.integer(rnorm(n = 5, mean = 3, sd = 2))
unidentified <- ("Unidentified")

Penstemonblock1uk <- data.frame(unidentified, Penvisitsuk)


#Block One

mergedpen_df <- bind_rows(
  Penstemonblock1butt %>% rename(Pollinator = butterfly, Visits = Penvisitsbutt),
  Penstemonblock1bumb %>% rename(Pollinator = bumblebee, Visits = Penvisitsbumb),
  Penstemonblock1sm  %>% rename(Pollinator = small, Visits = Penvisitssm),
  Penstemonblock1hon  %>% rename(Pollinator = honeybee, Visits = Penvisitshon),
  Penstemonblock1lg %>% rename(Pollinator=large, Visits= Penvisitslg),
  Penstemonblock1beetle %>% rename(Pollinator=beetles, Visits=Penvisitsbeetle),
  Penstemonblock1hum %>% rename(Pollinator=hummers,Visits=Penvisitshum),
  Penstemonblock1uk %>% rename(Pollinator=unidentified,Visits=Penvisitsuk)
)

view(mergedpen_df)


## Mutate these on:


Plant_ID1 <- rep((1:5),times=8)
#Block one

PenstemonBlockone = mergedpen_df %>% 
  dplyr::mutate(Block = "1") %>% 
  dplyr::mutate(Plant_ID = Plant_ID1) %>% 
  dplyr::mutate(Species = "Penstemon digitalis") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

###Penstemon digitalis block 2###

#Butterfly:

Penvisitsbutt2 <- as.integer(rnorm(n = 5, mean = 3, sd = 1))
butterfly2 <- ("Butterflies and Moths")

Penstemonblock2butt <- data.frame(butterfly2, Penvisitsbutt2)

#Bumblebee:

Penvisitsbumb2 <- as.integer(rnorm(n = 5, mean = 8, sd = 1.5))
bumblebee2 <- ("Bumblebees")
Penstemonblock2bumb <- data.frame (bumblebee2, Penvisitsbumb2)

#Small bees and flies:

Penvisitssm2 <- as.integer(rnorm(n = 5, mean = 4, sd = 1.5))
small2 <- ("Small Bees and Flies")

Penstemonblock2sm <- data.frame(small2, Penvisitssm2)

#Honey bee:

Penvisitshon2 <- as.integer(rnorm(n = 5, mean = 6, sd = 2))
honeybee2 <- ("Honey Bees")

Penstemonblock2hon <- data.frame(honeybee2, Penvisitshon2)

#Large Bees and Wasps:

Penvisitslg2 <- as.integer(rnorm(n = 5, mean = 2, sd = 2.5))
large2 <- ("Large Bees and Wasps")

Penstemonblock2lg <- data.frame(large2, Penvisitslg2)

#Beetles:

Penvisitsbeetle2 <- as.integer(rnorm(n = 5, mean = 0, sd = 0))
beetles2 <- ("Beetles")

Penstemonblock2beetle <- data.frame(beetles2, Penvisitsbeetle2)

#hummingbirds:

Penvisitshum2 <- as.integer(rnorm(n = 5, mean = 1.5, sd = 1))
hummers2 <- ("Hummingbirds")

Penstemonblock2hum <- data.frame(hummers2, Penvisitshum2)

#Unidentified:

Penvisitsuk2 <- as.integer(rnorm(n = 5, mean = 3, sd = 1.5))
unidentified2 <- ("Unidentified")

Penstemonblock2uk <- data.frame(unidentified2, Penvisitsuk2)


#Block Two

mergedpen2_df <- bind_rows(
  Penstemonblock2butt %>% rename(Pollinator = butterfly2, Visits = Penvisitsbutt2),
  Penstemonblock2bumb %>% rename(Pollinator = bumblebee2, Visits = Penvisitsbumb2),
  Penstemonblock2sm  %>% rename(Pollinator = small2, Visits = Penvisitssm2),
  Penstemonblock2hon  %>% rename(Pollinator = honeybee2, Visits = Penvisitshon2),
  Penstemonblock2lg %>% rename(Pollinator=large2, Visits= Penvisitslg2),
  Penstemonblock2beetle %>% rename(Pollinator=beetles2, Visits=Penvisitsbeetle2),
  Penstemonblock2hum %>% rename(Pollinator=hummers2,Visits=Penvisitshum2),
  Penstemonblock2uk %>% rename(Pollinator=unidentified2,Visits=Penvisitsuk2)
)

view(mergedpen2_df)


## Mutate these on:


Plant_ID1 <- rep((1:5),times=8)
#Block two

PenstemonBlocktwo = mergedpen2_df %>% 
  dplyr::mutate(Block = "2") %>% 
  dplyr::mutate(Plant_ID = Plant_ID1) %>% 
  dplyr::mutate(Species = "Penstemon digitalis") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

###Penstemon digitalis Block three###


#Butterfly:

Penvisitsbutt3 <- as.integer(rnorm(n = 5, mean = 2.5, sd = 2))
butterfly3 <- ("Butterflies and Moths")

Penstemonblock3butt <- data.frame(butterfly3, Penvisitsbutt3)

#Bumblebee:

Penvisitsbumb3 <- as.integer(rnorm(n = 5, mean = 7, sd = 1.5))
bumblebee3 <- ("Bumblebees")

Penstemonblock3bumb <- data.frame (bumblebee3, Penvisitsbumb3)


#Small bees and flies:

Penvisitssm3 <- as.integer(rnorm(n = 5, mean = 3, sd = 2))
small3 <- ("Small Bees and Flies")

Penstemonblock3sm <- data.frame(small3, Penvisitssm3)

#Honey bee:

Penvisitshon3 <- as.integer(rnorm(n = 5, mean = 5, sd = 2))
honeybee3 <- ("Honey Bees")

Penstemonblock3hon <- data.frame(honeybee3, Penvisitshon3)

#Large Bees and Wasps:

Penvisitslg3 <- as.integer(rnorm(n = 5, mean =3, sd = 2))
large3 <- ("Large Bees and Wasps")

Penstemonblock3lg <- data.frame(large3, Penvisitslg3)

#Beetles:

Penvisitsbeetle3 <- as.integer(rnorm(n = 5, mean = 0, sd = 0))
beetles3 <- ("Beetles")

Penstemonblock3beetle <- data.frame(beetles3,Penvisitsbeetle3)

#hummingbirds:

Penvisitshum3 <- as.integer(rnorm(n = 5, mean = 2, sd = 0.5))
hummers3 <- ("Hummingbirds")

Penstemonblock3hum <- data.frame(hummers3, Penvisitshum3)

#Unidentified:

Penvisitsuk3 <- as.integer(rnorm(n = 5, mean =4, sd = 1))
unidentified3 <- ("Unidentified")

Penstemonblock3uk <- data.frame(unidentified3, Penvisitsuk3)

#Block Three

mergedpen3_df <- bind_rows(
  Penstemonblock3butt %>% rename(Pollinator = butterfly3, Visits = Penvisitsbutt3),
  Penstemonblock3bumb %>% rename(Pollinator = bumblebee3, Visits = Penvisitsbumb3),
  Penstemonblock3sm  %>% rename(Pollinator = small3, Visits = Penvisitssm3),
  Penstemonblock3hon  %>% rename(Pollinator = honeybee3, Visits = Penvisitshon3),
  Penstemonblock3lg %>% rename(Pollinator=large3, Visits= Penvisitslg3),
  Penstemonblock3beetle %>% rename(Pollinator=beetles3, Visits=Penvisitsbeetle3),
  Penstemonblock3hum %>% rename(Pollinator=hummers3,Visits=Penvisitshum3),
  Penstemonblock3uk %>% rename(Pollinator=unidentified3,Visits=Penvisitsuk3)
)

view(mergedpen3_df)


## Mutate these on:


Plant_ID1 <- rep((1:5),times=8)
#Block three

PenstemonBlockthree = mergedpen3_df %>% 
  dplyr::mutate(Block = "3") %>% 
  dplyr::mutate(Plant_ID = Plant_ID1) %>% 
  dplyr::mutate(Species = "Penstemon digitalis") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

#Final Penstemon Dataframe with all three blocks:

Penstemondf <- bind_rows(PenstemonBlockone,PenstemonBlocktwo,PenstemonBlockthree)

view(Penstemondf)


###Echinaceae purpurea block one###

#Butterflies and moths:

Echvisitsbutt <- as.integer(rnorm(n = 5, mean = 7, sd = 2))
butterfly <- ("Butterflies and Moths")

Echinaceaeblock1butt <- data.frame(butterfly, Echvisitsbutt)

#Bumblebees:

Echvisitsbumb <- as.integer(rnorm(n = 5, mean = 8, sd = 1.5))
bumblebee <- ("Bumblebees")

Echinaceaeblock1bumb <- data.frame (bumblebee, Echvisitsbumb)

#Small bees and flies:

Echvisitssm <- as.integer(rnorm(n = 5, mean = 5, sd = 3))
small <- ("Small Bees and Flies")

Echinaceaeblock1sm <- data.frame(small, Echvisitssm)

#Honey bee:

Echvisitshon <- as.integer(rnorm(n = 5, mean = 6, sd = 3))
honeybee <- ("Honey Bees")

Echinaceaeblock1hon <- data.frame(honeybee, Echvisitshon)

#Large Bees and Wasps:

Echvisitslg <- as.integer(rnorm(n = 5, mean = 5, sd = 2.5))
large <- ("Large Bees and Wasps")

Echinaceaeblock1lg <- data.frame(large, Echvisitslg)

#Beetles:

Echvisitsbeetle <- as.integer(rnorm(n = 5, mean = 0, sd = 0))
beetles <- ("Beetles")

Echinaceaeblock1beetle <- data.frame(beetles, Echvisitsbeetle)

#hummingbirds:

Echvisitshum <- as.integer(rnorm(n = 5, mean =0, sd = 0))
hummers <- ("Hummingbirds")

Echinaceaeblock1hum <- data.frame(hummers, Echvisitshum)

#Unidentified:

Echvisitsuk <- as.integer(rnorm(n = 5, mean = 5, sd = 1))
unidentified <- ("Unidentified")

Echinaceaeblock1uk <- data.frame(unidentified, Echvisitsuk)


#Block One

mergedech_df <- bind_rows(
  Echinaceaeblock1butt %>% rename(Pollinator = butterfly, Visits = Echvisitsbutt),
  Echinaceaeblock1bumb %>% rename(Pollinator = bumblebee, Visits = Echvisitsbumb),
  Echinaceaeblock1sm  %>% rename(Pollinator = small, Visits = Echvisitssm),
  Echinaceaeblock1hon  %>% rename(Pollinator = honeybee, Visits = Echvisitshon),
  Echinaceaeblock1lg %>% rename(Pollinator=large, Visits= Echvisitslg),
  Echinaceaeblock1beetle %>% rename(Pollinator=beetles, Visits=Echvisitsbeetle),
  Echinaceaeblock1hum %>% rename(Pollinator=hummers,Visits=Echvisitshum),
  Echinaceaeblock1uk %>% rename(Pollinator=unidentified,Visits=Echvisitsuk)
)

view(mergedech_df)


## Mutate these on:


Plant_ID1 <- rep((1:5),times=8)
#Block one

EchinaceaBlockone = mergedech_df %>% 
  dplyr::mutate(Block = "1") %>% 
  dplyr::mutate(Plant_ID = Plant_ID1) %>% 
  dplyr::mutate(Species = "Echinaceae purpurea") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

###Echinaceae purpurea block two###

#Butterflies and moths:

Echvisitsbutt2 <- as.integer(rnorm(n = 5, mean = 8, sd = 1.5))
butterfly2 <- ("Butterflies and Moths")

Echinaceaeblock2butt <- data.frame(butterfly2, Echvisitsbutt2)

#Bumblebees:

Echvisitsbumb2 <- as.integer(rnorm(n = 5, mean = 7, sd = 2))
bumblebee2 <- ("Bumblebees")

Echinaceaeblock2bumb <- data.frame (bumblebee2, Echvisitsbumb2)

#Small bees and flies:

Echvisitssm2 <- as.integer(rnorm(n = 5, mean = 6, sd = 2))
small2 <- ("Small Bees and Flies")

Echinaceaeblock2sm <- data.frame(small2, Echvisitssm2)

#Honey bee:

Echvisitshon2 <- as.integer(rnorm(n = 5, mean = 5, sd = 2.5))
honeybee2 <- ("Honey Bees")

Echinaceaeblock2hon <- data.frame(honeybee2, Echvisitshon2)

#Large Bees and Wasps:

Echvisitslg2 <- as.integer(rnorm(n = 5, mean = 4, sd = 3))
large2 <- ("Large Bees and Wasps")

Echinaceaeblock2lg <- data.frame(large2, Echvisitslg2)

#Beetles:

Echvisitsbeetle2 <- as.integer(rnorm(n = 5, mean = 0, sd = 0))
beetles2 <- ("Beetles")

Echinaceaeblock2beetle <- data.frame(beetles2, Echvisitsbeetle2)

#hummingbirds:

Echvisitshum2 <- as.integer(rnorm(n = 5, mean =0, sd = 0))
hummers2 <- ("Hummingbirds")

Echinaceaeblock2hum <- data.frame(hummers2, Echvisitshum2)

#Unidentified:

Echvisitsuk2 <- as.integer(rnorm(n = 5, mean = 5, sd = 3))
unidentified2 <- ("Unidentified")

Echinaceaeblock2uk <- data.frame(unidentified2, Echvisitsuk2)


#Block two

mergedech2_df <- bind_rows(
  Echinaceaeblock2butt %>% rename(Pollinator = butterfly2, Visits = Echvisitsbutt2),
  Echinaceaeblock2bumb %>% rename(Pollinator = bumblebee2, Visits = Echvisitsbumb2),
  Echinaceaeblock2sm  %>% rename(Pollinator = small2, Visits = Echvisitssm2),
  Echinaceaeblock2hon  %>% rename(Pollinator = honeybee2, Visits = Echvisitshon2),
  Echinaceaeblock2lg %>% rename(Pollinator=large2, Visits= Echvisitslg2),
  Echinaceaeblock2beetle %>% rename(Pollinator=beetles2, Visits=Echvisitsbeetle2),
  Echinaceaeblock2hum %>% rename(Pollinator=hummers2,Visits=Echvisitshum2),
  Echinaceaeblock2uk %>% rename(Pollinator=unidentified2,Visits=Echvisitsuk2)
)

view(mergedech2_df)


## Mutate these on:


Plant_ID1 <- rep((1:5),times=8)
#Block two

EchinaceaBlocktwo = mergedech2_df %>% 
  dplyr::mutate(Block = "2") %>% 
  dplyr::mutate(Plant_ID = Plant_ID1) %>% 
  dplyr::mutate(Species = "Echinaceae purpurea") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

###Echinaceae purpurea block three###

#Butterflies and moths:

Echvisitsbutt3 <- as.integer(rnorm(n = 5, mean = 8, sd = 2))
butterfly3 <- ("Butterflies and Moths")

Echinaceaeblock3butt <- data.frame(butterfly3, Echvisitsbutt3)

#Bumblebees:

Echvisitsbumb3 <- as.integer(rnorm(n = 5, mean = 7.5, sd = 2))
bumblebee3 <- ("Bumblebees")

Echinaceaeblock3bumb <- data.frame (bumblebee3, Echvisitsbumb3)

#Small bees and flies:

Echvisitssm3 <- as.integer(rnorm(n = 5, mean = 5, sd = 2.5))
small3 <- ("Small Bees and Flies")

Echinaceaeblock3sm <- data.frame(small3, Echvisitssm3)

#Honey bee:

Echvisitshon3 <- as.integer(rnorm(n = 5, mean = 6, sd = 2))
honeybee3 <- ("Honey Bees")

Echinaceaeblock3hon <- data.frame(honeybee3, Echvisitshon3)

#Large Bees and Wasps:

Echvisitslg3 <- as.integer(rnorm(n = 5, mean = 5, sd = 2.5))
large3 <- ("Large Bees and Wasps")

Echinaceaeblock3lg <- data.frame(large3, Echvisitslg3)

#Beetles:

Echvisitsbeetle3 <- as.integer(rnorm(n = 5, mean = 0, sd = 0))
beetles3 <- ("Beetles")

Echinaceaeblock3beetle <- data.frame(beetles3, Echvisitsbeetle3)

#hummingbirds:

Echvisitshum3 <- as.integer(rnorm(n = 5, mean =0, sd = 0))
hummers3 <- ("Hummingbirds")

Echinaceaeblock3hum <- data.frame(hummers3, Echvisitshum3)

#Unidentified:

Echvisitsuk3 <- as.integer(rnorm(n = 5, mean = 5, sd = 3))
unidentified3 <- ("Unidentified")

Echinaceaeblock3uk <- data.frame(unidentified3, Echvisitsuk3)


#Block three

mergedech3_df <- bind_rows(
  Echinaceaeblock3butt %>% rename(Pollinator = butterfly3, Visits = Echvisitsbutt3),
  Echinaceaeblock3bumb %>% rename(Pollinator = bumblebee3, Visits = Echvisitsbumb3),
  Echinaceaeblock3sm  %>% rename(Pollinator = small3, Visits = Echvisitssm3),
  Echinaceaeblock3hon  %>% rename(Pollinator = honeybee3, Visits = Echvisitshon3),
  Echinaceaeblock3lg %>% rename(Pollinator=large3, Visits= Echvisitslg3),
  Echinaceaeblock3beetle %>% rename(Pollinator=beetles3, Visits=Echvisitsbeetle3),
  Echinaceaeblock3hum %>% rename(Pollinator=hummers3,Visits=Echvisitshum3),
  Echinaceaeblock3uk %>% rename(Pollinator=unidentified3,Visits=Echvisitsuk3)
)

view(mergedech3_df)


## Mutate these on:


Plant_ID1 <- rep((1:5),times=8)
#Block three

EchinaceaBlockthree = mergedpen_df %>% 
  dplyr::mutate(Block = "3") %>% 
  dplyr::mutate(Plant_ID = Plant_ID1) %>% 
  dplyr::mutate(Species = "Echinaceae purpurea") %>%
  dplyr::select(Species,Plant_ID,Block,Pollinator,Visits)

#Final Echinacea data frame with all three blocks:

Echinaceadf <- bind_rows(EchinaceaBlockone,EchinaceaBlocktwo,EchinaceaBlockthree)


view(Echinaceadf)


####Combine all three plant data frames for final data frame!###

#Make all negative numbers equal to zero (cannot have negative numbers of visits!)
#The presence of zeros simulates no visits of those pollinators on those flowers.

Gardendf <- bind_rows(Asclepiasdf,Penstemondf,Echinaceadf) 
Gardendf$Visits[Gardendf$Visits < 0] <- 0

view(Gardendf)

#Save the final dataframe since rerunning the code will change rnorm() visit values:

write.csv(Gardendf, file = "Gardenexperiment0.csv", row.names = FALSE)

#We will use this final data frame with all three plant species to run two analyses.
#One will see which plant has the most pollinator visits
#and one will see which plant attracts the greatest pollinator richness (species).

#Read in data file to use for analysis:
Gardenexperiment <- read.csv("Gardenexperiment0.csv") 

#What are the dimensions?
dim(Gardenexperiment)
str(Gardenexperiment)

view(Gardenexperiment)

###Pollinator Visitation###

#Data wrangling for visitation#

#Dataframe to use for modeling since we want to have the total number of pollinator visits
#combining all morphogroups for each individual plant. 
Gardenvisits <- Gardenexperiment %>%
  group_by(Plant_ID,Block,Species) %>%
  summarize(TotalVisits = sum(Visits))

#Simple summary stats without model#

Summaryvisits <- Gardenvisits %>% 
  group_by(Species) %>%
  summarize(visitsmean=mean(TotalVisits),   
            visitssd=sd(TotalVisits),
            visitsse=sd(TotalVisits)/sqrt(n()),
            li_visits=visitsmean-1.96*visitsse,
            ui_visits=visitsmean+1.96*visitsse)



#Could choose to filter out honeybees to see just native bees. Could also filter out Unidentified
#to only include known morphogroups. All groups were kept for this simulation
#since there are only eight groups to run analyses on. 

#Model Selection. We know we have count data and we have "Block" as a random effect, 
# so one of these two mixed models:

negbin_garden = glmer.nb(TotalVisits ~ Species  + (1 | Block), data = Gardenvisits) 

poisson_garden = glmer(TotalVisits ~ Species + (1 | Block), family = "poisson", data = Gardenvisits)

AICtab(negbin_garden, poisson_garden) 

#Use Poisson since the AIC is lower. 
#Since this is a small dataset, block is not accounting for any meaningful variation. 
#But I am keeping it for the sake of the simulation. 
#For my thesis data, models with different, sensible random effects could be compared against each other
#with AICtab to see which random effects should be included. 

#Statistics for reporting:

poisson_visits = glmer(TotalVisits ~ Species + (1 | Block), family = "poisson", data = Gardenvisits)

Anova (poisson_visits)

#Post-hoc test (include "response" for back-transformation):
emmeans(poisson_visits, pairwise ~ Species, type="response", adjust="tukey")


#emmeans for plotting ("response" for back-transformation):
garden.glmer.emm = as_tibble(emmeans::emmeans(poisson_visits, ~Species, type = "response"))

names(garden.glmer.emm) #to see what to insert as the y-axis in the plot. 

garden.glmer.plot = 
  ggplot(garden.glmer.emm, aes(x = Species, y = rate, ymin = asymp.LCL, ymax = asymp.UCL)) +
  geom_errorbar(width = 0.2) +
  geom_point(size = 5, shape=21,  #Shape allows the circles to be filled. 
             fill= c("pink","purple","white"),
             color = c("pink", "purple","black")) +
  ylim(20, 35) +
  ggtitle("Pollinator Visitation of Three Common \nNative Garden Flower") +
  ylab("Pollinator Visits per 10 Min") +
  xlab("Plant Species")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1)) + #To make species names at a 45 degree angle
  practical_theme()

#Put names in order of number of visits for the plot.
garden.glmer.emm$Species <- as.factor(garden.glmer.emm$Species)

levels(garden.glmer.emm$Species) 

garden.glmer.emm$Species<- factor(garden.glmer.emm$Species, 
                                  levels = c("Asclepias incarnata","Penstemon digitalis","Echinaceae purpurea"))


###Pollinator Richness###

#Data wrangling for richness#

#Overall richness of morpho-groups across blocks:

Richnessdf <- Gardenexperiment %>% 
  group_by(Species) %>% 
  filter(Visits >0) %>% 
  dplyr::distinct(Pollinator) %>% 
  dplyr::tally(name="Richness")


#Create new dataframe to use for summary statistics and modeling:

Richnessblocks <- Gardenexperiment %>% 
  filter(Visits >0) %>% 
  group_by(Plant_ID,Block,Species) %>% 
  dplyr::distinct(Pollinator) %>% 
  dplyr::tally(name="Richness")

#Calculate summary statistics comparing blocks:

summaryrichness <- Richnessblocks %>% 
  group_by(Species) %>% 
  summarize(richnessmean=mean(Richness),   
            richnesssd=sd(Richness),
            richnessse=sd(Richness)/sqrt(n()),
            li_richness=richnessmean-1.96*richnessse,
            ui_richness=richnessmean+1.96*richnessse)


#Model Selection. We know we have count data and we 
#do not need to include "Block" as a random effect since we are comparing blocks, 
# so one of these two  models:
rich_poisson = glm(Richness ~ Species, family = "poisson", data = Richnessblocks)

rich_negbin = MASS::glm.nb(Richness ~ Species, data = Richnessblocks) 

AICtab(rich_poisson, rich_negbin) 

#Use Poisson since AIC is lower and the model doesn't get a warning.

#Statistics for reporting
rich_poisson = glm(Richness ~ Species, family = "poisson", data = Richnessblocks)

Anova (rich_poisson)

#There is no statistically significant difference, so no need to run post-hoc test. 

#emmeans for plotting ("response" for back-transformation):
garden2.glmer.emm = as_tibble(emmeans::emmeans(rich_poisson, ~Species, type = "response"))

names(garden2.glmer.emm) #to see what to insert as the y-axis in the plot. 

garden2.glmer.plot = 
  ggplot(garden2.glmer.emm, aes(x = Species, y = rate, ymin = asymp.LCL, ymax = asymp.UCL)) +
  geom_errorbar(width = 0.2) +
  geom_point(size = 5, shape=21,  #Shape allows the circles to be filled. 
             fill= c("pink","purple","white"),
             color = c("pink", "purple","black")) +
  ylim(0, 15) +
  ggtitle("Pollinator Richness of Three Common \nNative Garden Flower") +
  ylab("Pollinator Richness per 10 Min") +
  xlab("Plant Species")+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1)) + #To make species names at a 45 degree angle
  practical_theme()

#Put names in the same order as the previous plot.
garden2.glmer.emm$Species <- as.factor(garden2.glmer.emm$Species)

levels(garden2.glmer.emm$Species) 

garden2.glmer.emm$Species<- factor(garden2.glmer.emm$Species, 
                                  levels = c("Asclepias incarnata","Penstemon digitalis","Echinaceae purpurea"))

###Ideas for Future Directions###

#Finding visits of each pollinator morphogroup for each plant species#

#Total visits per pollinator per plant species#
Morphogroups <- Gardenexperiment %>% 
  group_by(Plant_ID,Block,Species,Pollinator)  %>% 
  dplyr::summarize(TotalVisits = sum(Visits))

#Summary statistics:

Morphogroupsummary <- Morphogroups %>% 
  group_by(Species,Pollinator) %>%
  summarize(visitsmean=mean(TotalVisits),   
            visitssd=sd(TotalVisits),
            visitsse=sd(TotalVisits)/sqrt(n()),
            li_visits=visitsmean-1.96*visitsse,
            ui_visits=visitsmean+1.96*visitsse)

#Grouped bar chart#

Morphogroupplot <- ggplot(data = Morphogroupsummary, 
                  aes(x = Pollinator, y = visitsmean, 
                      fill = Species)) + 
  geom_col(position = position_dodge(width=0.9), color="black") +  
  geom_errorbar(aes(ymin = li_visits, ymax = ui_visits),
                position = position_dodge(width=0.9),width = 0.2) + 
  ylab("Pollinator Visits per 10 Min") +
  xlab("Pollinator Morphogroups")+
  ggtitle("Morphogroup Visits per Plant Species")+
  ylim(0, 9) +
  scale_fill_manual(name = "Plant Species",values = c("pink","purple","white")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))+
  practical_theme()


