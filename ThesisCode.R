library(dplyr)
library(tidyr)
library(fuzzyjoin)
library(hms)
library(lubridate)
library(ggplot2)
library(ggeffects)

#GARDEN SITES FILTERING
#Barber Surgeons
barber_may1 <- read.csv("BarberSurgeons1")
barber_may2 <- read.csv("BarberSurgeons2")
barber_may3 <- read.csv("BarberSurgeons3")
barber_may4 <- read.csv("BarberSurgeons4")
barber_may5 <- read.csv("BarberSurgeons5")
barber_wk1 <- rbind(barber_may1, barber_may2, barber_may3, barber_may4, barber_may5)
barber_wk1 <- barber_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
barber_wk1 <- barber_wk1%>%mutate(DATE=dmy(DATE))
barber_wk1 <- barber_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
barber_wk1 <- barber_wk1%>%mutate(TIME = as_hms(TIME))
barber_wk1 <- barber_wk1%>%mutate(site_name="BarberSurgeons")

#Christchurch
christchurch_wk1 <- read.csv("Christchurch")
christchurch_wk1 <- christchurch_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
christchurch_wk1 <- christchurch_wk1%>%mutate(DATE=dmy(DATE))
christchurch_wk1 <- christchurch_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
christchurch_wk1 <- christchurch_wk1%>%mutate(TIME = as_hms(TIME))
christchurch_wk1 <- christchurch_wk1%>%mutate(site_name="ChristchurchGreyfriars")

#Cleary Gardens
cleary_wk1 <- read.csv("ClearyGardens")
cleary_wk1 <- cleary_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
cleary_wk1 <- cleary_wk1%>%mutate(DATE=dmy(DATE))
cleary_wk1 <- cleary_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
cleary_wk1 <- cleary_wk1%>%mutate(TIME = as_hms(TIME))
cleary_wk1 <- cleary_wk1%>%mutate(site_name="ClearyGardens")

#Inner Temple
inner_wk1 <- read.csv("InnerTemple")
inner_wk1 <- inner_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
inner_wk1 <- inner_wk1%>%mutate(DATE=dmy(DATE))
inner_wk1 <- inner_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
inner_wk1 <- inner_wk1%>%mutate(TIME = as_hms(TIME))
inner_wk1 <- inner_wk1%>%mutate(site_name="InnerTemple")

#combining garden sites into one dataframe
garden_wk1 <- rbind(barber_wk1, christchurch_wk1, cleary_wk1, inner_wk1)

garden_wk1 <- garden_wk1%>%filter(
  (dmy(DATE) > dmy("10/06/2025") | 
     (dmy(DATE) == dmy("10/06/2025") & as_hms(TIME) >= as_hms("20:30:00"))) &
    (dmy(DATE) < dmy("17/06/2025") | 
       (dmy(DATE) == dmy("17/06/2025") & as_hms(TIME) <= as_hms("05:30:00")))
)

garden_wk1_prob <- garden_wk1%>%filter(PROBABILITY > 0.8)
garden_wk1_prob <- garden_wk1_prob%>%mutate(Site="Garden")
garden_wk1_prob <- garden_wk1_prob%>%select(Site, site_name, DATE, TIME, SPECIES.GROUP)

#GREEN ROOF FILTERING
#Fenchurch
fenchurch <- read.csv("Fenchurch")
fenchurch <- fenchurch%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
fenchurch <- fenchurch%>%mutate(DATE=dmy(DATE))
fenchurch <- fenchurch%>%mutate(DATE=format(DATE, "%d/%m/%y"))
fenchurch <- fenchurch%>%mutate(TIME = as_hms(TIME))
fenchurch <- fenchurch%>%mutate(site_name="120Fenchurch")

#Aldgate
aldgate <- read.csv("Aldgate")
aldgate <- aldgate%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
aldgate <- aldgate%>%mutate(DATE=dmy(DATE))
aldgate <- aldgate%>%mutate(DATE=format(DATE, "%d/%m/%y"))
aldgate <- aldgate%>%mutate(TIME = as_hms(TIME))
aldgate <- aldgate%>%mutate(site_name="Aldgate")

#Cannon Bridge
cannon <- read.csv("CannonBridge")
cannon <- cannon%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
cannon <- cannon%>%mutate(DATE=dmy(DATE))
cannon <- cannon%>%mutate(DATE=format(DATE, "%d/%m/%y"))
cannon <- cannon%>%mutate(TIME = as_hms(TIME))
cannon <- cannon%>%mutate(site_name="CannonBridge")

#Guildhall
guildhall <- read.csv("Guildhall")
guildhall <- guildhall%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
guildhall <- guildhall%>%mutate(DATE=dmy(DATE))
guildhall <- guildhall%>%mutate(DATE=format(DATE, "%d/%m/%y"))
guildhall <- guildhall%>%mutate(TIME = as_hms(TIME))
guildhall <- guildhall%>%mutate(site_name="Guildhall")

#Nomura
nomura <- read.csv("Nomura")
nomura <- nomura%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
nomura <- nomura%>%mutate(DATE=dmy(DATE))
nomura <- nomura%>%mutate(DATE=format(DATE, "%d/%m/%y"))
nomura <- nomura%>%mutate(TIME = as_hms(TIME))
nomura <- nomura%>%mutate(site_name="Nomura")

#Weil
weil <- read.csv("Weil")
weil <- weil%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
weil <- weil%>%mutate(DATE=dmy(DATE))
weil <- weil%>%mutate(DATE=format(DATE, "%d/%m/%y"))
weil <- weil%>%mutate(TIME = as_hms(TIME))
weil <- weil%>%mutate(site_name="Weil")

#Wood Street
wood_roof <- read.csv("WoodRoof")
wood_roof <- wood_roof%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
wood_roof <- wood_roof%>%mutate(DATE=dmy(DATE))
wood_roof <- wood_roof%>%mutate(DATE=format(DATE, "%d/%m/%y"))
wood_roof <- wood_roof%>%mutate(TIME = as_hms(TIME))
wood_roof <- wood_roof%>%mutate(site_name="Wood")

#combining all green roofs into one dataframe
green_wk1 <- rbind(fenchurch, aldgate, cannon, guildhall, nomura, weil, wood_roof)

green_wk1 <- green_wk1%>%filter(
  (dmy(DATE) > dmy("10/06/2025") | 
     (dmy(DATE) == dmy("10/06/2025") & as_hms(TIME) >= as_hms("20:30:00"))) &
    (dmy(DATE) < dmy("17/06/2025") | 
       (dmy(DATE) == dmy("17/06/2025") & as_hms(TIME) <= as_hms("05:30:00")))
)

green_wk1 <- green_wk1%>%mutate(Site="GreenRoof")

green_wk1_prob <- green_wk1%>%filter(PROBABILITY > 0.8)
green_wk1_prob <- green_wk1_prob%>%select(Site, site_name, DATE, TIME, SPECIES.GROUP)

#CONVENTIONAL ROOF FILTERING
#Charterhouse
charter <- read.csv("Charterhouse")
charter <- charter%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
charter <- charter%>%mutate(DATE=dmy(DATE))
charter <- charter%>%mutate(DATE=format(DATE, "%d/%m/%y"))
charter <- charter%>%mutate(TIME = as_hms(TIME))
charter <- charter%>%mutate(site_name="79Charterhouse")

#Mansion House
mansion <- read.csv("MansionHouse")
mansion <- mansion%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
mansion <- mansion%>%mutate(DATE=dmy(DATE))
mansion <- mansion%>%mutate(DATE=format(DATE, "%d/%m/%y"))
mansion <- mansion%>%mutate(TIME = as_hms(TIME))
mansion <- mansion%>%mutate(site_name="MansionHouse")

#Walbrook Wharf
walbrook <- read.csv("WalbrookWharf")
walbrook <- walbrook%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
walbrook <- walbrook%>%mutate(DATE=dmy(DATE))
walbrook <- walbrook%>%mutate(DATE=format(DATE, "%d/%m/%y"))
walbrook <- walbrook%>%mutate(TIME = as_hms(TIME))
walbrook <- walbrook%>%mutate(site_name="WalbrookWharf")

#combining all conventional roofs into one dataframe
conventional_wk1 <- rbind(charter, mansion, walbrook)

conventional_wk1 <- conventional_wk1%>%filter(
  (dmy(DATE) > dmy("10/06/2025") | 
     (dmy(DATE) == dmy("10/06/2025") & as_hms(TIME) >= as_hms("20:30:00"))) &
    (dmy(DATE) < dmy("17/06/2025") | 
       (dmy(DATE) == dmy("17/06/2025") & as_hms(TIME) <= as_hms("05:30:00")))
)

conventional_wk1 <- conventional_wk1%>%mutate(Site="ConventionalRoof")

conventional_wk1_prob <- conventional_wk1%>%filter(PROBABILITY > 0.8)
conventional_wk1_prob <- conventional_wk1_prob%>%select(Site, site_name, DATE, TIME, SPECIES.GROUP)

#STREET FILTERING
#Aldermanbury St
aldermanbury_wk1 <- read.csv("Aldermanbury")
aldermanbury_wk1 <- aldermanbury_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
aldermanbury_wk1 <- aldermanbury_wk1%>%mutate(DATE=dmy(DATE))
aldermanbury_wk1 <- aldermanbury_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
aldermanbury_wk1 <- aldermanbury_wk1%>%mutate(TIME = as_hms(TIME))
aldermanbury_wk1 <- aldermanbury_wk1%>%mutate(site_name="AldermanburyStreet")

#Angel Ln
angel_wk1 <- read.csv("Angel")
angel_wk1 <- angel_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
angel_wk1 <- angel_wk1%>%mutate(DATE=dmy(DATE))
angel_wk1 <- angel_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
angel_wk1 <- angel_wk1%>%mutate(TIME = as_hms(TIME))
angel_wk1 <- angel_wk1%>%mutate(site_name="AngelLane")

#Basinghall Ave
basinghall_wk1 <- read.csv("Basinghall")
basinghall_wk1 <- basinghall_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
basinghall_wk1 <- basinghall_wk1%>%mutate(DATE=dmy(DATE))
basinghall_wk1 <- basinghall_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
basinghall_wk1 <- basinghall_wk1%>%mutate(TIME = as_hms(TIME))
basinghall_wk1 <- basinghall_wk1%>%mutate(site_name="BasinghallAvenue")

#Cloak Ln
cloak_wk1 <- read.csv("Cloak")
cloak_wk1 <- cloak_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
cloak_wk1 <- cloak_wk1%>%mutate(DATE=dmy(DATE))
cloak_wk1 <- cloak_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
cloak_wk1 <- cloak_wk1%>%mutate(TIME = as_hms(TIME))
cloak_wk1 <- cloak_wk1%>%mutate(site_name="CloakLane")

#College St
college_wk1 <- read.csv("College")
college_wk1 <- college_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
college_wk1 <- college_wk1%>%mutate(DATE=dmy(DATE))
college_wk1 <- college_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
college_wk1 <- college_wk1%>%mutate(TIME = as_hms(TIME))
college_wk1 <- college_wk1%>%mutate(site_name="CollegeStreet")

#Distaff Ln
distaff_wk1 <- read.csv("Distaff")
distaff_wk1 <- distaff_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
distaff_wk1 <- distaff_wk1%>%mutate(DATE=dmy(DATE))
distaff_wk1 <- distaff_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
distaff_wk1 <- distaff_wk1%>%mutate(TIME = as_hms(TIME))
distaff_wk1 <- distaff_wk1%>%mutate(site_name="DistaffLane")

#Friday St
friday_wk1 <- read.csv("Friday")
friday_wk1 <- friday_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
friday_wk1 <- friday_wk1%>%mutate(DATE=dmy(DATE))
friday_wk1 <- friday_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
friday_wk1 <- friday_wk1%>%mutate(TIME = as_hms(TIME))
friday_wk1 <- friday_wk1%>%mutate(site_name="FridayStreet")

#Garlick Hill
garlick_wk1 <- read.csv("Garlick")
garlick_wk1 <- garlick_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
garlick_wk1 <- garlick_wk1%>%mutate(DATE=dmy(DATE))
garlick_wk1 <- garlick_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
garlick_wk1 <- garlick_wk1%>%mutate(TIME = as_hms(TIME))
garlick_wk1 <- garlick_wk1%>%mutate(site_name="GarlickHill")

#Gutter Ln
gutter_wk1 <- read.csv("Gutter")
gutter_wk1 <- gutter_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
gutter_wk1 <- gutter_wk1%>%mutate(DATE=dmy(DATE))
gutter_wk1 <- gutter_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
gutter_wk1 <- gutter_wk1%>%mutate(TIME = as_hms(TIME))
gutter_wk1 <- gutter_wk1%>%mutate(site_name="GutterLane")

#Huggin Hill
huggin_wk1 <- read.csv("Huggin")
huggin_wk1 <- huggin_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
huggin_wk1 <- huggin_wk1%>%mutate(DATE=dmy(DATE))
huggin_wk1 <- huggin_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
huggin_wk1 <- huggin_wk1%>%mutate(TIME = as_hms(TIME))
huggin_wk1 <- huggin_wk1%>%mutate(site_name="HugginHill")

#Little Britain
littlebritain_wk1 <- read.csv("LittleBritain")
littlebritain_wk1 <- littlebritain_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
littlebritain_wk1 <- littlebritain_wk1%>%mutate(DATE=dmy(DATE))
littlebritain_wk1 <- littlebritain_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
littlebritain_wk1 <- littlebritain_wk1%>%mutate(TIME = as_hms(TIME))
littlebritain_wk1 <- littlebritain_wk1%>%mutate(site_name="LittleBritain")

#Noble St
noble_wk1 <- read.csv("Noble")
noble_wk1 <- noble_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
noble_wk1 <- noble_wk1%>%mutate(DATE=dmy(DATE))
noble_wk1 <- noble_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
noble_wk1 <- noble_wk1%>%mutate(TIME = as_hms(TIME))
noble_wk1 <- noble_wk1%>%mutate(site_name="NobleStreet")

#Paternoster Row
paternoster_wk1 <- read.csv("Basinghall")
paternoster_wk1 <- paternoster_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
paternoster_wk1 <- paternoster_wk1%>%mutate(DATE=dmy(DATE))
paternoster_wk1 <- paternoster_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
paternoster_wk1 <- paternoster_wk1%>%mutate(TIME = as_hms(TIME))
paternoster_wk1 <- paternoster_wk1%>%mutate(site_name="PaternosterRow")

#Swan Ln
swan_wk1 <- read.csv("Swan")
swan_wk1 <- swan_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
swan_wk1 <- swan_wk1%>%mutate(DATE=dmy(DATE))
swan_wk1 <- swan_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
swan_wk1 <- swan_wk1%>%mutate(TIME = as_hms(TIME))
swan_wk1 <- swan_wk1%>%mutate(site_name="SwanLane")

#Wood St
wood_wk1 <- read.csv("WoodStreet")
wood_wk1 <- wood_wk1%>%select(ORIGINAL.FILE.NAME, SPECIES, SPECIES.GROUP, CALL.TYPE, PROBABILITY, SURVEY.DATE, TIME)%>%rename(IN.FILE=ORIGINAL.FILE.NAME, DATE=SURVEY.DATE)
wood_wk1 <- wood_wk1%>%mutate(DATE=dmy(DATE))
wood_wk1 <- wood_wk1%>%mutate(DATE=format(DATE, "%d/%m/%y"))
wood_wk1 <- wood_wk1%>%mutate(TIME = as_hms(TIME))
wood_wk1 <- wood_wk1%>%mutate(site_name="WoodStreet")

#combining all streets into one dataframe
street_wk1 <- rbind(aldermanbury_wk1, angel_wk1, basinghall_wk1, cloak_wk1, college_wk1, distaff_wk1, friday_wk1, garlick_wk1, gutter_wk1, huggin_wk1, littlebritain_wk1, noble_wk1, paternoster_wk1, swan_wk1, wood_wk1)

street_wk1_prob <- street_wk1%>%filter(PROBABILITY > 0.8)
street_wk1_prob <- street_wk1_prob%>%mutate(Site="Street")
street_wk1_prob <- street_wk1_prob%>%select(Site, site_name, DATE, TIME, SPECIES.GROUP)

#separating into wooded and non-wooded streets
wooded_street <- rbind(aldermanbury_wk1, angel_wk1, basinghall_wk1, college_wk1, friday_wk1, huggin_wk1, littlebritain_wk1, noble_wk1)
nonwooded_street <- rbind(cloak_wk1, distaff_wk1, garlick_wk1, gutter_wk1, paternoster_wk1, swan_wk1, wood_wk1)

#SITE CLASSIFICATION
garden <- garden_wk1%>%mutate(habitat_type ="Garden")
greenroof <- green_wk1%>%mutate(habitat_type ="GreenRoof")
conventional <- conventional_wk1%>%mutate(habitat_type ="ConventionalRoof")

wooded_street <- c("AldermanburyStreet", "AngelLane", "BasinghallAvenue", "CollegeStreet", "FridayStreet", "HugginHill", "LittleBritain", "NobleStreet")
wooded_nonwooded <- street_wk1%>%mutate(habitat_type = if_else(site_name %in% wooded_street, "WoodedStreet", "NonWoodedStreet"))

all_sites <- rbind(wooded_nonwooded, garden, greenroof, conventional)

#filtering out low confidence scores and bird classifications
sites_species <- all_sites%>%filter((SPECIES == "No ID") | (PROBABILITY > 0.8))
sites_species <- sites_species%>%mutate(SPECIES.GROUP = if_else(SPECIES == "No ID", "noise", SPECIES.GROUP))
sites_species <- sites_species%>%filter(SPECIES.GROUP != "bird")
sites_species <- sites_species%>%mutate(SPECIES.GROUP = case_when(SPECIES.GROUP %in% c("moth", "bush-cricket") ~ "insect", TRUE ~ SPECIES.GROUP))

sites_species <- sites_species%>%mutate(DATE=dmy(DATE))
sites_species <- sites_species%>%mutate(TIME = as_hms(TIME))
sites_species <- sites_species%>%mutate(hour = hour(TIME), hour_night = case_when(hour >= 20 ~ hour, hour < 6   ~ hour + 24))
sites_species <- sites_species%>%filter(hour >= 20 | hour < 6)

#filtering to only bat and noise IDs
sites_bat <- all_sites%>%filter((SPECIES == "No ID") | (PROBABILITY > 0.8 & SPECIES.GROUP == "bat"))
sites_bat <- sites_bat%>%mutate(SPECIES.GROUP = if_else(SPECIES == "No ID", "noise", SPECIES.GROUP))

sites_bat <- sites_bat%>%mutate(DATE=dmy(DATE))
sites_bat <- sites_bat%>%mutate(TIME = as_hms(TIME))
sites_bat <- sites_bat%>%mutate(hour = hour(TIME), hour_night = case_when(hour >= 20 ~ hour, hour < 6   ~ hour + 24))
sites_bat <- sites_bat%>%filter(hour >= 20 | hour < 6)

#GREEN/BLUE COVER
cover <- read.xlsx("cover.xlsx", sheet = 1)
sites_cover <- sites_bat%>%left_join(cover, by = "site_name")
sites_cover <- sites_cover%>%select(SPECIES.GROUP, DATE, TIME, hour, hour_night, site_name, habitat_type.x, Site.x, green_cover, blue_cover)
sites_cover <- sites_cover%>%rename(habitat_type=habitat_type.x, Site=Site.x)

#setting desired order of sites
desired_order <- c("Garden", "GreenRoof", "WoodedStreet", "ConventionalRoof", "NonWoodedStreet")

#NORMALIZED SPECIES BY SITE
#calculating mean counts for species by site
species_normal <- sites_species%>%group_by(habitat_type, site_name, SPECIES.GROUP) %>%
  tally() %>%
  group_by(habitat_type, SPECIES.GROUP) %>%
  summarise(mean_count = mean(n), .groups = "drop")

species_normal$habitat_type <- factor(species_normal$habitat_type, levels = desired_order)
species_normal$SPECIES.GROUP <- factor(species_normal$SPECIES.GROUP, levels = c("bat", "insect", "small mammal", "noise"))

ggplot(species_normal, aes(x = site_class, y = mean_count, fill = SPECIES.GROUP)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(
    x = "Habitat Type",
    y = "Mean Number of Detections",
    fill = "Detection Type",
  ) +
  scale_fill_manual(values = c(
    "bat" = "#659ACA",
    "insect" = "#68D497",
    "noise" = "#EC4747",
    "small mammal" = "#ECDD62"
  ),
  labels = c(
    "bat" = "Bat",
    "insect" = "Insect",
    "noise" = "Noise",
    "small mammal" = "Small mammal"
  ))+
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    legend.title = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 12)
  )

#COUNT SUMMARY
count_summary <- stats_summary %>%
  group_by(habitat_type) %>%
  summarise(
    mean_bat = mean(Bat, na.rm = TRUE),
    sd_bat = sd(Bat, na.rm = TRUE),
    mean_noise = mean(Noise, na.rm = TRUE),
    sd_noise = sd(Noise, na.rm = TRUE)
  )

#STATS
#editing data set to add log ratio
stats_summary <- sites_bat%>%group_by(site_name, habitat_type, hour, hour_night) %>%
  summarise(
    Bat = sum(SPECIES.GROUP == "bat"),
    Noise = sum(SPECIES.GROUP == "noise"),
    ratio = Bat / (Noise + 1),
    log_ratio = log1p(ratio),
    .groups = "drop"
  )

stats_summary$habitat_type <- factor(stats_summary$habitat_type, levels = desired_order)
stats_summary$log_noise_bat <- log((stats_summary$Noise + 0.5) / (stats_summary$Bat + 0.5))

#editing data set with cover values to add log ratio
cover_stats_summary <- sites_cover%>%group_by(site_name, habitat_type, hour, hour_night, green_cover, blue_cover) %>%
  summarise(
    Bat = sum(SPECIES.GROUP == "bat"),
    Noise = sum(SPECIES.GROUP == "noise"),
    ratio = Bat / (Noise + 1),
    log_ratio = log1p(ratio),
    .groups = "drop"
  )

cover_stats_summary$habitat_type <- factor(cover_stats_summary$habitat_type, levels = desired_order)
cover_stats_summary$log_noise_bat <- log((cover_stats_summary$Noise + 0.5) / (cover_stats_summary$Bat + 0.5))

#GAM models
library(mgcv)
gam_smooths <- gam(Bat ~ habitat_type + s(Noise, by = habitat_type) + s(site_name, bs = "re"), 
                   family = nb(link = "log"), data = stats_summary)
summary(gam_smooths)
plot(gam_smooths)

gam_cover <- gam(log_noise_bat ~ habitat_type + s(hour_night) + s(green_cover) + s(blue_cover, k = 5) + s(site_name, bs = "re"), data = cover_stats_summary, method = "REML")
summary(gam_cover)
plot(gam_cover)

#PROPORTION PLOT
#editing data set to rename species IDs to Noise and Bat
bat_graph <- sites_bat%>%
  mutate(Type = case_when(
    SPECIES == "No ID" ~ "Noise",
    PROBABILITY > 0.8 ~ "Bat"
  )) %>%
  group_by(habitat_type, Type) %>%
  summarise(n = n(), .groups = "drop")

bat_graph$habitat_type <- factor(bat_graph$habitat_type, levels = desired_order)
stats_summary$habitat_type <- factor(stats_summary$habitat_type, levels = desired_order)

#proportion plot
p1 <- ggplot(bat_graph, aes(x = habitat_type, y = n, fill = Type)) +
  geom_bar(stat = "identity", position = "fill") +
  labs(y = "Proportion", x = "Habitat Type", fill = "Detection Type") + scale_fill_manual(values = c(
    "Bat" = "#659ACA",
    "Noise" = "#EC4747"
  )) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    legend.title = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 12)
  )

#lot ratio plot
p2 <- ggplot(stats_summary, aes(
  x = habitat_type,
  y = log_noise_bat,
  fill = habitat_type  # Mapped here!
)) +
  geom_boxplot(color = "black", outlier.shape = 16, outlier.colour = "firebrick") +
  labs(
    x = "Habitat Type",
    y = "Log Ratio of Noise to Bat Activity",
    fill = "Habitat Type"
  ) +
  scale_fill_manual(values = c(
    "Garden" = "#DC267F",
    "GreenRoof" = "#785EF0",
    "WoodedStreet" = "#FFB000",
    "ConventionalRoof" = "#5DBFD6",
    "NonWoodedStreet" = "#FE6100"
  )) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14)
  ) + guides(fill = "none")

(p1 / p2) +
  plot_annotation(tag_levels = 'a', tag_prefix = '(', tag_suffix = ')') &
  theme(plot.tag = element_text(size = 16, face = "bold", family = "Times New Roman"))

#HOURLY PLOT
#mean bat and noise counts by hour with SD
hour_summary <- stats_summary %>%
  group_by(hour_night) %>%
  summarise(
    mean_bat_ratio = mean(Bat, na.rm = TRUE),
    sd_bat_ratio = sd(Bat, na.rm = TRUE),
    mean_noise_ratio = mean(Noise, na.rm = TRUE),
    sd_noise_ratio = sd(Noise, na.rm = TRUE)
  )

hour_long <- hour_summary %>%
  pivot_longer(cols = c(mean_bat_ratio, mean_noise_ratio),
               names_to = "type", values_to = "mean") %>%
  mutate(sd = ifelse(type == "mean_bat_ratio", hour_summary$sd_bat_ratio, hour_summary$sd_noise_ratio),
         label = ifelse(type == "mean_bat_ratio", "Bat", "Noise"))

ggplot(hour_long, aes(x = hour_night, y = mean, color = label)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = pmax(mean - sd, 0), ymax = mean + sd), width = 0.2, alpha = 0.5) +
  scale_x_continuous(breaks = 20:29, labels = c("20", "21", "22", "23", "00", "01", "02", "03", "04", "05")) +
  scale_y_continuous(limits = c(0, NA)) + 
  labs(x = "Hour of Night", y = "Mean Count", color = "Detection Type") +
  scale_color_manual(values = c(
    "Bat" = "#659ACA",
    "Noise" = "#EC4747"
  )) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    legend.title = element_text(size = 14, face = "bold"),
    legend.text = element_text(size = 12)
  )

#STATS HOURLY PLOT
#includes category of all sites combined
stats_summary$site_combined <- "AllSites"
stats_with_all <- rbind(
  stats_summary,
  stats_summary %>% mutate(habitat_type = site_combined)
)

#labels for the multi-panel graph
panel_labels <- c("(a) All sites", "(b) Garden", "(c) Green roof", "(d) Wooded street", "(e) Conventional roof", "(f) Non-wooded street")

stats_with_all$habitat_type <- factor(stats_with_all$habitat_type, levels = c("AllSites", "Garden", "GreenRoof", "WoodedStreet", "ConventionalRoof", "NonWoodedStreet"))
levels(stats_with_all$habitat_type) <- panel_labels

panel_colors <- c(
  "(a) All sites" = "black",
  "(b) Garden" = "#DC267F",
  "(c) Green roof" = "#785EF0",
  "(d) Wooded street" = "#FFB000",
  "(e) Conventional roof" = "#5DBFD6",
  "(f) Non-wooded street" = "#FE6100"
)

ggplot(stats_with_all, aes(x = hour_night, y = log_noise_bat, color = habitat_type)) +
  geom_point(alpha = 0.3, color = "#232323") +
  geom_smooth(method = "gam", formula = y ~ s(x, k = 3), size = 1) +
  facet_wrap(~ habitat_type, ncol = 2) +
  scale_color_manual(values = panel_colors) +
  scale_x_continuous(
    limits = c(20, 29),
    breaks = 20:29,
    labels = c("20", "21", "22", "23", "00", "01", "02", "03", "04", "05")
  ) +
  labs(
    x = "Hour of Night",
    y = "Log Ratio of Noise to Bat Activity"
  ) +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.title.y = element_text(size = 16, face = "bold"),
    axis.text.x = element_text(size = 14),
    axis.text.y = element_text(size = 14),
    strip.text = element_text(size = 12, face = "bold"),
    panel.spacing = unit(1, "lines"),
    legend.position = "none"
  )

#SUPPLEMENTARY STATS
gam_bat_noise <- gam(
  Bat ~ habitat_type + s(Noise) + s(site_name, bs = "re"),
  data = stats_summary,
  family=nb(),
  method = "REML"
)
summary(gam_bat_noise)
plot(gam_bat_noise)

library(lmerTest)
lmer_bat_noise <- lmer(Bat ~ Noise + (1 | site_name), data = stats_summary)
summary(lmer_bat_noise)
plot(lmer_bat_noise)

lmer_interaction <- lmer(Bat ~ Noise * habitat_type + (1 | site_name), data = stats_summary)
summary(lmer_interaction)

AIC(gam_smooths, gam_bat_noise, lmer_bat_noise, lmer_interaction)

gamm_bat_noise_exp <- gam(
  Bat ~ habitat_type + s(Noise) + s(hour_night) + s(green_cover) + s(blue_cover, k = 5) + s(site_name, bs = "re"),
  data = cover_stats_summary,
  family=nb(),
  method = "REML"
)
summary(gamm_bat_noise_exp)
plot(gamm_bat_noise_exp)

gamm_ratio <- gam(log_noise_bat ~ habitat_type + s(site_name, bs = "re"), data = stats_summary, method = "REML")
summary(gamm_ratio)
plot(gamm_ratio)

#GREEN/BLUE COVER GRAPHS
c1 <- ggplot(cover_stats_summary, aes(x = green_cover, y = log_noise_bat)) +
  geom_point() +
  geom_smooth(method = "lm", color = "forestgreen") +
  labs(x = "% Green Cover", y = "Log Ratio of Noise to Bat Activity") +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    strip.text = element_text(size = 16, face = "bold"),
    panel.spacing = unit(1, "lines"),
    legend.position = "none"
  )

c2 <- ggplot(cover_stats_summary, aes(x = blue_cover, y = log_noise_bat)) +
  geom_point() +
  geom_smooth(method = "lm", color = "blue") +
  labs(x = "% Blue Cover", y = "Log Ratio of Noise to Bat Activity") +
  theme_minimal(base_family = "Times New Roman") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title.x = element_text(size = 20, face = "bold"),
    axis.title.y = element_text(size = 20, face = "bold"),
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 18),
    strip.text = element_text(size = 16, face = "bold"),
    panel.spacing = unit(1, "lines"),
    legend.position = "none"
  )

(c1 | c2) + plot_annotation(
  tag_levels = 'a',
  tag_prefix = '(',
  tag_suffix = ')'
) &
  theme(
    plot.tag = element_text(size = 20, face = "bold", family = "Times New Roman")
  )