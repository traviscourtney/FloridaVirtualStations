#####Introduction#####

#The following code imports CoralReefWatch Florida Keys 5 km Single-Pixel Virtual station data to map the coral reef stations, determine which years experienced ecologically significant and ecologically severe heat stress between regions for the years 1985 to 2024 with Version 3.4 Thermal History product suite. 

#https://coralreefwatch.noaa.gov/product/vs_single_pixel_exp/florida_keys.php

#Data accessed 29 September 2025

#####Load Packages#####
library(tidyverse)
library(lubridate)
library(ggmap)
library(RColorBrewer)
library(scales)
library(patchwork)
library(tigris)
library(ggthemes)

#####Import Data#####
DryTortugasNursery=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_DryTortugasNursery.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
DryTortugasNursery$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_DryTortugasNursery.txt")[3,1])
DryTortugasNursery$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_DryTortugasNursery.txt")[5,1])
DryTortugasNursery$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_DryTortugasNursery.txt")[7,1])+1
DryTortugasNursery$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_DryTortugasNursery.txt")[1,1])
DryTortugasNursery$Region="DryTortugas"

SandKey=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SandKey.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
SandKey$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SandKey.txt")[3,1])
SandKey$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SandKey.txt")[5,1])
SandKey$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SandKey.txt")[7,1])+1
SandKey$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SandKey.txt")[1,1])
SandKey$Region="LowerKeys"

EasternDryRocks=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_EasternDryRocks.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
EasternDryRocks$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_EasternDryRocks.txt")[3,1])
EasternDryRocks$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_EasternDryRocks.txt")[5,1])
EasternDryRocks$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_EasternDryRocks.txt")[7,1])+1
EasternDryRocks$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_EasternDryRocks.txt")[1,1])
EasternDryRocks$Region="LowerKeys"

LooeKeyReef=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_LooeKeyReef.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
LooeKeyReef$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_LooeKeyReef.txt")[3,1])
LooeKeyReef$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_LooeKeyReef.txt")[5,1])
LooeKeyReef$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_LooeKeyReef.txt")[7,1])+1
LooeKeyReef$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_LooeKeyReef.txt")[1,1])
LooeKeyReef$Region="LowerKeys"

NewfoundHarbor=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_NewfoundHarbor.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
NewfoundHarbor$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_NewfoundHarbor.txt")[3,1])
NewfoundHarbor$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_NewfoundHarbor.txt")[5,1])
NewfoundHarbor$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_NewfoundHarbor.txt")[7,1])+1
NewfoundHarbor$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_NewfoundHarbor.txt")[1,1])
NewfoundHarbor$Region="LowerKeys"

SombreroReef=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SombreroReef.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
SombreroReef$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SombreroReef.txt")[3,1])
SombreroReef$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SombreroReef.txt")[5,1])
SombreroReef$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SombreroReef.txt")[7,1])+1
SombreroReef$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_SombreroReef.txt")[1,1])
SombreroReef$Region="MiddleKeys"

MarathonPachReefs=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MarathonPatchReefs.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
MarathonPachReefs$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MarathonPatchReefs.txt")[3,1])
MarathonPachReefs$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MarathonPatchReefs.txt")[5,1])
MarathonPachReefs$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MarathonPatchReefs.txt")[7,1])+1
MarathonPachReefs$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MarathonPatchReefs.txt")[1,1])
MarathonPachReefs$Region="MiddleKeys"

CheecaRocks=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CheecaRocks.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
CheecaRocks$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CheecaRocks.txt")[3,1])
CheecaRocks$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CheecaRocks.txt")[5,1])
CheecaRocks$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CheecaRocks.txt")[7,1])+1
CheecaRocks$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CheecaRocks.txt")[1,1])
CheecaRocks$Region="UpperKeys"

HenandChickensReef=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HenandChickensReef.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
HenandChickensReef$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HenandChickensReef.txt")[3,1])
HenandChickensReef$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HenandChickensReef.txt")[5,1])
HenandChickensReef$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HenandChickensReef.txt")[7,1])+1
HenandChickensReef$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HenandChickensReef.txt")[1,1])
HenandChickensReef$Region="UpperKeys"

TavernierNurseries=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_TavernierNurseries.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
TavernierNurseries$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_TavernierNurseries.txt")[3,1])
TavernierNurseries$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_TavernierNurseries.txt")[5,1])
TavernierNurseries$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_TavernierNurseries.txt")[7,1])+1
TavernierNurseries$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_TavernierNurseries.txt")[1,1])
TavernierNurseries$Region="UpperKeys"

MolassesReef=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MolassesReef.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
MolassesReef$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MolassesReef.txt")[3,1])
MolassesReef$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MolassesReef.txt")[5,1])
MolassesReef$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MolassesReef.txt")[7,1])+1
MolassesReef$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_MolassesReef.txt")[1,1])
MolassesReef$Region="UpperKeys"

HorseshoeReef=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HorseshoeReef.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
HorseshoeReef$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HorseshoeReef.txt")[3,1])
HorseshoeReef$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HorseshoeReef.txt")[5,1])
HorseshoeReef$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HorseshoeReef.txt")[7,1])+1
HorseshoeReef$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_HorseshoeReef.txt")[1,1])
HorseshoeReef$Region="UpperKeys"

CarysfortReef=read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CarysfortReef.txt", skip = 14) %>% 
  filter(YYYY<2025) %>% 
  mutate(date=make_date(YYYY,MM,DD))
CarysfortReef$Latitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CarysfortReef.txt")[3,1])
CarysfortReef$Longitude=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CarysfortReef.txt")[5,1])
CarysfortReef$BleachingThreshold=as.numeric(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CarysfortReef.txt")[7,1])+1
CarysfortReef$Site=as.character(read_csv("Data/AtlanticOcean_Florida_FloridaKeys_CarysfortReef.txt")[1,1])
CarysfortReef$Region="UpperKeys"

CoralTempFK=rbind(DryTortugasNursery,SandKey,EasternDryRocks,LooeKeyReef,NewfoundHarbor,SombreroReef,MarathonPachReefs,CheecaRocks,HenandChickensReef,TavernierNurseries,MolassesReef,HorseshoeReef,CarysfortReef)

######Map of Florida#####
Site_Coordinates=CoralTempFK %>% 
  group_by(Region,Site) %>% 
  summarize(Longitude=mean(Longitude),Latitude=mean(Latitude)) %>% 
  mutate(Region = fct_relevel(Region, "UpperKeys", "MiddleKeys", "LowerKeys", "DryTortugas"))

options(tigris_class = "sf")

FKmap=counties(state = "FK", cb = TRUE)

Figure1=ggplot() +
  geom_sf (data=FKmap,fill = '#A9A9A9', aes (geometry = geometry, fill='white'))+
  geom_point(data=Site_Coordinates %>% mutate(Region = fct_relevel(Region, "UpperKeys", "MiddleKeys", "LowerKeys", "DryTortugas")),mapping=aes(x=Longitude,y=Latitude,color=Region),size=5)+
  scale_color_brewer(palette = "RdYlBu")+
  scale_shape_manual(values=c(15,18,16,17))+
  scale_y_continuous(limits = c(23.475,26.225), expand = c(0, 0)) +
  scale_x_continuous(limits = c(-83.875,-79.225), expand = c(0, 0)) +
  xlab("")+
  ylab("")+
  theme_tufte()+
  theme(text = element_text(size=24),
        plot.title = element_text(vjust = -8),
        legend.title=element_blank(),
        axis.text.x = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks = element_blank(),
        rect = element_blank(),
        legend.position="top",
        legend.box = "horizontal",
        strip.background = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.background = element_blank(),
        panel.spacing = unit(2, "lines"))
ggsave('Figure1.pdf', Figure1, width = 16, height = 6, dpi = 300)

######Which years experienced ecologically significant and ecologically severe heat stress?#####
Figure2=CoralTempFK %>% 
  group_by(YYYY) %>% 
  summarize(max_DHW=max(DHW)) %>% 
  ggplot()+
  geom_bar(stat='identity',position='dodge',aes(x=YYYY,y=max_DHW))+
  geom_hline(yintercept=4,linetype="dashed",size=1,color="#fdae61")+
  geom_hline(yintercept=8,linetype="dashed",size=1,color="#d73027")+
  geom_hline(yintercept=0)+
  scale_x_continuous(expand = c(0,1), limits=c(1984,2025),breaks = seq(1980,2026,2))+
  scale_y_continuous(expand = c(0,0), limits=c(0,26),breaks = seq(0,25,5))+
  xlab("Year")+
  ylab("Annual Max Degree Heating Weeks")+
  theme_classic()+
  theme(text = element_text(size=16),
        legend.title=element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(colour = "black"),
        axis.text.y = element_text(colour = "black"),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing.y = unit(1, "lines"))
ggsave('Figure2.pdf', Figure2, width = 11, height = 6, dpi = 300)

Appendix1=CoralTempFK %>% 
  mutate(Region = fct_relevel(Region, "UpperKeys", "MiddleKeys", "LowerKeys", "DryTortugas")) %>%
  group_by(Region,YYYY) %>% 
  summarize(max_DHW=max(DHW)) %>% 
  ggplot()+
  geom_bar(stat='identity',position='dodge',aes(x=YYYY,y=max_DHW))+
  facet_grid(Region~.)+
  geom_hline(yintercept=4,linetype="dashed",size=1,color="#fdae61")+
  geom_hline(yintercept=8,linetype="dashed",size=1,color="#d73027")+
  geom_hline(yintercept=0)+
  scale_x_continuous(expand = c(0,1), limits=c(1984,2025),breaks = seq(1980,2026,2))+
  scale_y_continuous(expand = c(0,0), limits=c(0,25),breaks = seq(0,20,5))+
  xlab("Year")+
  ylab("Annual Max Degree Heating Weeks")+
  theme_classic()+
  theme(text = element_text(size=16),
        legend.title=element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(colour = "black"),
        axis.text.y = element_text(colour = "black"),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.spacing.y = unit(1, "lines"))
ggsave('Appendix1.pdf', Appendix1, width = 11, height = 9, dpi = 300)

Appendix2=CoralTempFK %>% 
  mutate(Site = paste(Region,Site, sep="-")) %>% 
  group_by(Site,YYYY) %>% 
  summarize(max_DHW=max(DHW)) %>% 
  ggplot()+
  geom_bar(stat='identity',position='dodge',aes(x=YYYY,y=max_DHW))+
  facet_wrap(.~Site,ncol=1)+
  geom_hline(yintercept=4,linetype="dashed",size=1,color="#fdae61")+
  geom_hline(yintercept=8,linetype="dashed",size=1,color="#d73027")+
  geom_hline(yintercept=0)+
  scale_x_continuous(expand = c(0,0.5), limits=c(1984,2025),breaks = seq(1980,2026,2))+
  scale_y_continuous(expand = c(0,0), limits=c(0,25),breaks = seq(0,20,5))+
  xlab("Year")+
  ylab("Annual Max Degree Heating Weeks")+
  theme_classic()+
  theme(text = element_text(size=16),
        plot.title = element_text(vjust = -8),
        legend.title=element_blank(),
        axis.title.x = element_blank(),
        axis.text.x = element_text(colour = "black"),
        axis.text.y = element_text(colour = "black"),
        legend.position="top",
        legend.box = "vertical",
        strip.background = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_blank(),
        panel.background = element_blank(),
        panel.spacing = unit(0, "lines"))
ggsave('Appendix2.pdf', Appendix2, width = 13, height = 15, dpi = 300)
