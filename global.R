
packages <- c("shiny", "shinydashboard", "corrplot", "graphics", "ggplot2", 
              "leaflet", "sf", "rnaturalearth", "rnaturalearthdata", "dplyr","esquisse")

for(package in packages){
  if(!require(package, character.only = TRUE)) {
    install.packages(package)
  }
}



library(shiny)
library(shinydashboard)

library(corrplot)
library(graphics)
library(ggplot2)

#install.packages(c("leaflet", "sf", "rnaturalearth", "rnaturalearthdata", "dplyr"))
library(leaflet)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(dplyr)

options(scipen=10)

#cause_of_deaths VIZ.csv (zde jsou procentuelní zastoupení, názvy důvodů smrtí dlouhé) 
#cause_of_deaths VIZ2.csv (zde jsou procentuelní zastoupení, názvy důvodů smrtí zkracené) 
#cause_of_deaths_original_dataset VIZ.csv (jde jsou absolutní počty smrtí, názvy důvodů smrtí zkracene)
#cause_of_deaths_original_dataset VIZ2.csv (jde jsou absolutní počty smrtí, názvy důvodů smrtí dlouhé)


#potřeba si nastavit složku ve které všechny soubory budu mít
current_dir <- dirname(rstudioapi::getActiveDocumentContext()$path)
setwd(current_dir)

#setwd('/Users/pavelstec/Documents/python/data na predmety/causes od deaths/zpracovavani/vizualizace')

dat <- read.csv(file = 'cause_of_deaths_original_dataset VIZ2.csv',sep=";", dec = "." ,header = TRUE) 
dat2 <- read.csv(file = 'cause_of_deaths_original_dataset VIZ.csv',sep=";", dec = "." ,header = TRUE) 
dat3 <- read.csv(file = 'cause_of_deaths VIZ.csv',sep=";", dec = "." ,header = TRUE) 
#dat

f_year <- function(give_year){subset(dat, Year == give_year)}
f_state <- function(give_state){subset(dat, Code == give_state | Country.Territory==give_state)}
codes_of_states<-f_year(1990)[,2]
names_of_states<-f_year(1990)[,1] 
What_years<-f_state("Czechia")[,3]
name_of_cause<-colnames(f_year(1990)[,4:34])


f_year2 <- function(give_year){subset(dat2, Year == give_year)}
f_state2 <- function(give_state){subset(dat2, Code == give_state | Country.Territory==give_state)}
codes_of_states2<-f_year2(1990)[,2]
names_of_states2<-f_year2(1990)[,1] 
What_years2<-f_state2("Czechia")[,3]
name_of_cause2<-colnames(f_year2(1990)[,4:34])

f_year3 <- function(give_year){subset(dat3, Year == give_year)}
f_state3 <- function(give_state){subset(dat3, Code == give_state | Country.Territory==give_state)}
codes_of_states3<-f_year3(1990)[,2]
names_of_states3<-f_year3(1990)[,1] 
What_years3<-f_state3("Czechia")[,3]
name_of_cause3<-colnames(f_year3(1990)[,4:34])


Europestates<-function(give_year){subset(f_year3(give_year), Continent=="Europe")}
Africastates<-function(give_year){subset(f_year3(give_year), Continent=="Africa")} 
Asiastates<-function(give_year){subset(f_year3(give_year), Continent=="Asia")}
Oceaniastates<-function(give_year){subset(f_year3(give_year), Continent=="Oceania")}
NorthAmericastates<-function(give_year){subset(f_year3(give_year), Continent=="North America")}
SouthAmericastates<-function(give_year){subset(f_year3(give_year), Continent=="South America")}
give_cause="Malaria"
piecontinent<-function(give_year,give_cause){c("Europe"=sum(Europestates(give_year)[,give_cause]),"Africa"=sum(Africastates(give_year)[,give_cause]),"Asia"=sum(Asiastates(give_year)[,give_cause]),"Ocenania"=sum(Oceaniastates(give_year)[,give_cause]),"North America"=sum(NorthAmericastates(give_year)[,give_cause]),"South America"=sum(SouthAmericastates(give_year)[,give_cause]))}


f_year4 <- function(give_year){subset(dat3, Year == give_year)}
f_state4 <- function(give_state){subset(dat3, Code == give_state | Country.Territory==give_state)}
codes_of_states4<-f_year4(1990)[,2]
names_of_states4<-f_year4(1990)[,1] 
What_years4<-f_state4("Czechia")[,3]
name_of_cause4<-colnames(f_year4(1990)[,4:34])


Europestates4<-function(give_year){subset(f_year4(give_year), Continent=="Europe")}
Africastates4<-function(give_year){subset(f_year4(give_year), Continent=="Africa")} 
Asiastates4<-function(give_year){subset(f_year4(give_year), Continent=="Asia")}
Oceaniastates4<-function(give_year){subset(f_year4(give_year), Continent=="Oceania")}
NorthAmericastates4<-function(give_year){subset(f_year4(give_year), Continent=="North America")}
SouthAmericastates4<-function(give_year){subset(f_year4(give_year), Continent=="South America")}

piecontinent4<-function(give_year,give_cause){c("Europe"=sum(Europestates4(give_year)[,give_cause]),"Africa"=sum(Africastates4(give_year)[,give_cause]),"Asia"=sum(Asiastates4(give_year)[,give_cause]),"Ocenania"=sum(Oceaniastates4(give_year)[,give_cause]),"North America"=sum(NorthAmericastates4(give_year)[,give_cause]),"South America"=sum(SouthAmericastates4(give_year)[,give_cause]))}



give_year=1999
give_state="Czechia"



f_yearmap <- function(give_year){subset(dat, Year == give_year)}
f_statemap <- function(give_state){subset(dat, Code == give_state | Country.Territory==give_state)}
codes_of_statesmap<-f_yearmap(1990)[,2]
names_of_statesmap<-f_yearmap(1990)[,1] 
What_yearsmap<-f_statemap("Czechia")[,3]
name_of_causemap<-colnames(f_yearmap(1990)[,4:34])


give_yearmap=1999
give_statemap="Czechia"
give_causemap="Alzheimer.s.Disease.and.Other.Dementias"




numeric_name_of_cause <- function(){
  nazvy<-data.frame(name_of_cause3,as.numeric(match(name_of_cause3, unique(name_of_cause3)))+3)  
  colnames(nazvy)=c("Nazev","cislo")
  nazvy
} 

numeric_name_of_cause()


