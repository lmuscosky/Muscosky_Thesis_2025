install.packages("landscapemetrics")
library(landscapemetrics)
library(sf)

#load green cover data
green <- st_read("green.shp")
green <- st_transform(green, 27700)

#load blue cover data
blue <- st_read("blue.shp")
blue <- st_transform(blue, 27700)

#GARDEN SITES
#Barber Surgeons
barber <- st_as_sf(data.frame(lon=-0.09495, lat=51.51777), coords=c("lon", "lat"), crs=4326)
barber_buffer <- st_buffer(st_transform(barber, 27700), dist=200)
barber_buffer_area <- sum(st_area(barber_buffer))

barber_green <- st_intersection(green, barber_buffer)

barber_green_area <- sum(st_area(barber_green))

barber_cover <- (barber_green_area/barber_buffer_area)*100
print(barber_cover)

barber_blue <- st_intersection(blue, barber_buffer)

barber_blue_area <- sum(st_area(barber_blue))

barber_blue_cover <- (barber_blue_area/barber_buffer_area)*100
print(barber_blue_cover)

#Christchurch
church <- st_as_sf(data.frame(lon=-0.09893, lat=51.51578), coords=c("lon", "lat"), crs=4326)
church_buffer <- st_buffer(st_transform(church, 27700), dist=200)
church_buffer_area <- sum(st_area(church_buffer))

church_green <- st_intersection(green, church_buffer)

church_green_area <- sum(st_area(church_green))

church_cover <- (church_green_area/church_buffer_area)*100
print(church_cover)

church_blue <- st_intersection(blue, church_buffer)

church_blue_area <- sum(st_area(church_blue))

church_blue_cover <- (church_blue_area/church_buffer_area)*100
print(church_blue_cover)

#Cleary Gardens
cleary <- st_as_sf(data.frame(lon=-0.09511, lat=51.51169), coords=c("lon", "lat"), crs=4326)
cleary_buffer <- st_buffer(st_transform(cleary, 27700), dist=200)
cleary_buffer_area <- sum(st_area(cleary_buffer))

cleary_green <- st_intersection(green, cleary_buffer)

cleary_green_area <- sum(st_area(cleary_green))

cleary_cover <- (cleary_green_area/cleary_buffer_area)*100
print(cleary_cover)

cleary_blue <- st_intersection(blue, cleary_buffer)

cleary_blue_area <- sum(st_area(cleary_blue))

cleary_blue_cover <- (cleary_blue_area/cleary_buffer_area)*100
print(cleary_blue_cover)

#Inner Temple
inner <- st_as_sf(data.frame(lon=-0.10951, lat=51.51169), coords=c("lon", "lat"), crs=4326)
inner_buffer <- st_buffer(st_transform(inner, 27700), dist=200)
inner_buffer_area <- sum(st_area(inner_buffer))

inner_green <- st_intersection(green, inner_buffer)

inner_green_area <- sum(st_area(inner_green))

inner_cover <- (inner_green_area/inner_buffer_area)*100
print(inner_cover)

inner_blue <- st_intersection(blue, inner_buffer)

inner_blue_area <- sum(st_area(inner_blue))

inner_blue_cover <- (inner_blue_area/inner_buffer_area)*100
print(inner_blue_cover)

#ROOF SITES
#Cannon Bridge
cannonbridge <- st_as_sf(data.frame(lon=-0.08993, lat=51.50997), coords=c("lon", "lat"), crs=4326)
cannon_buffer <- st_buffer(st_transform(cannonbridge, 27700), dist=200)
cannon_buffer_area <- sum(st_area(cannon_buffer))

cannon_green <- st_intersection(green, cannon_buffer)

cannon_green_area <- sum(st_area(cannon_green))

cannon_cover <- (cannon_green_area/cannon_buffer_area)*100
print(cannon_cover)

cannon_blue <- st_intersection(blue, cannon_buffer)

cannon_blue_area <- sum(st_area(cannon_blue))

cannon_blue_cover <- (cannon_blue_area/cannon_buffer_area)*100
print(cannon_blue_cover)

#Guildhall
guild <- st_as_sf(data.frame(lon=-0.09205, lat=51.51601), coords=c("lon", "lat"), crs=4326)
guild_buffer <- st_buffer(st_transform(guild, 27700), dist=200)
guild_buffer_area <- sum(st_area(guild_buffer))

guild_green <- st_intersection(green, guild_buffer)

guild_green_area <- sum(st_area(guild_green))

guild_cover <- (guild_green_area/guild_buffer_area)*100
print(guild_cover)

guild_blue <- st_intersection(blue, guild_buffer)

guild_blue_area <- sum(st_area(guild_blue))

guild_blue_cover <- (guild_blue_area/guild_buffer_area)*100
print(guild_blue_cover)

#Nomura
nomura1 <- st_as_sf(data.frame(lon=-0.08579, lat=51.51459), coords=c("lon", "lat"), crs=4326)
nomura_buffer <- st_buffer(st_transform(nomura1, 27700), dist=200)
nomura_buffer_area <- sum(st_area(nomura_buffer))

nomura_green <- st_intersection(green, nomura_buffer)

nomura_green_area <- sum(st_area(nomura_green))

nomura_cover <- (nomura_green_area/nomura_buffer_area)*100
print(nomura_cover)

nomura_blue <- st_intersection(blue, nomura_buffer)

nomura_blue_area <- sum(st_area(nomura_blue))

nomurablue_cover <- (nomura_blue_area/nomura_buffer_area)*100
print(nomurablue_cover)

#Walbrook
wharf <- st_as_sf(data.frame(lon=-0.09165, lat=51.51055), coords=c("lon", "lat"), crs=4326)
walbrook_buffer <- st_buffer(st_transform(wharf, 27700), dist=200)
walbrook_buffer_area <- sum(st_area(walbrook_buffer))

walbrook_green <- st_intersection(green, walbrook_buffer)

walbrook_green_area <- sum(st_area(walbrook_green))

walbrook_cover <- (walbrook_green_area/walbrook_buffer_area)*100
print(walbrook_cover)

walbrook_blue <- st_intersection(blue, walbrook_buffer)

walbrook_blue_area <- sum(st_area(walbrook_blue))

walbrook_blue_cover <- (walbrook_blue_area/walbrook_buffer_area)*100
print(walbrook_blue_cover)

#Wood
woodroof <- st_as_sf(data.frame(lon=-0.09429, lat=51.51443), coords=c("lon", "lat"), crs=4326)
woodroof_buffer <- st_buffer(st_transform(woodroof, 27700), dist=200)
woodroof_buffer_area <- sum(st_area(woodroof_buffer))

woodroof_green <- st_intersection(green, woodroof_buffer)

woodroof_green_area <- sum(st_area(woodroof_green))

woodroof_cover <- (woodroof_green_area/woodroof_buffer_area)*100
print(woodroof_cover)

woodroof_blue <- st_intersection(blue, woodroof_buffer)

woodroof_blue_area <- sum(st_area(woodroof_blue))

woodroof_blue_cover <- (woodroof_blue_area/woodroof_buffer_area)*100
print(woodroof_blue_cover)

#79Charterhouse
charterhouse <- st_as_sf(data.frame(lon=-0.10243, lat=51.51977), coords=c("lon", "lat"), crs=4326)
charterhouse_buffer <- st_buffer(st_transform(charterhouse, 27700), dist=200)
charterhouse_buffer_area <- sum(st_area(charterhouse_buffer))

charterhouse_green <- st_intersection(green, charterhouse_buffer)

charterhouse_green_area <- sum(st_area(charterhouse_green))

charterhouse_cover <- (charterhouse_green_area/charterhouse_buffer_area)*100
print(charterhouse_cover)

charterhouse_blue <- st_intersection(blue, charterhouse_buffer)

charterhouse_blue_area <- sum(st_area(charterhouse_blue))

charterhouse_blue_cover <- (charterhouse_blue_area/charterhouse_buffer_area)*100
print(charterhouse_blue_cover)

#MansionHouse
mansionhouse <- st_as_sf(data.frame(lon=-0.08921, lat=51.51332), coords=c("lon", "lat"), crs=4326)
mansionhouse_buffer <- st_buffer(st_transform(mansionhouse, 27700), dist=200)
mansionhouse_buffer_area <- sum(st_area(mansionhouse_buffer))

mansionhouse_green <- st_intersection(green, mansionhouse_buffer)

mansionhouse_green_area <- sum(st_area(mansionhouse_green))

mansionhouse_cover <- (mansionhouse_green_area/mansionhouse_buffer_area)*100
print(mansionhouse_cover)

mansionhouse_blue <- st_intersection(blue, mansionhouse_buffer)

mansionhouse_blue_area <- sum(st_area(mansionhouse_blue))

mansionhouse_blue_cover <- (mansionhouse_blue_area/mansionhouse_buffer_area)*100
print(mansionhouse_blue_cover)

#120Fenchurch
fen <- st_as_sf(data.frame(lon=-0.08087, lat=51.51222), coords=c("lon", "lat"), crs=4326)
fen_buffer <- st_buffer(st_transform(fen, 27700), dist=200)
fen_buffer_area <- sum(st_area(fen_buffer))

fen_green <- st_intersection(green, fen_buffer)

fen_green_area <- sum(st_area(fen_green))

fen_cover <- (fen_green_area/fen_buffer_area)*100
print(fen_cover)

fen_blue <- st_intersection(blue, fen_buffer)

fen_blue_area <- sum(st_area(fen_blue))

fen_blue_cover <- (fen_blue_area/fen_buffer_area)*100
print(fen_blue_cover)

#Aldgate
aldgateschool <- st_as_sf(data.frame(lon=-0.07756, lat=51.51370), coords=c("lon", "lat"), crs=4326)
aldgateschool_buffer <- st_buffer(st_transform(aldgateschool, 27700), dist=200)
aldgateschool_buffer_area <- sum(st_area(aldgateschool_buffer))

aldgateschool_green <- st_intersection(green, aldgateschool_buffer)

aldgateschool_green_area <- sum(st_area(aldgateschool_green))

aldgateschool_cover <- (aldgateschool_green_area/aldgateschool_buffer_area)*100
print(aldgateschool_cover)

aldgateschool_blue <- st_intersection(blue, aldgateschool_buffer)

aldgateschool_blue_area <- sum(st_area(aldgateschool_blue))

aldgateschool_blue_cover <- (aldgateschool_blue_area/aldgateschool_buffer_area)*100
print(aldgateschool_blue_cover)

#Weil
weil1 <- st_as_sf(data.frame(lon=-0.11032, lat=51.51591), coords=c("lon", "lat"), crs=4326)
weil_buffer <- st_buffer(st_transform(weil1, 27700), dist=200)
weil_buffer_area <- sum(st_area(weil_buffer))

weil_green <- st_intersection(green, weil_buffer)

weil_green_area <- sum(st_area(weil_green))

weil_cover <- (weil_green_area/weil_buffer_area)*100
print(weil_cover)

weil_blue <- st_intersection(blue, weil_buffer)

weil_blue_area <- sum(st_area(weil_blue))

weil_blue_cover <- (weil_blue_area/weil_buffer_area)*100
print(weil_blue_cover)

#STREET SITES
#Angel Ln
angel <- st_as_sf(data.frame(lon=-0.08930355082851228, lat=51.509507896490646), coords=c("lon", "lat"), crs=4326)
angel_buffer <- st_buffer(st_transform(angel, 27700), dist=200)
angel_buffer_area <- sum(st_area(angel_buffer))

angel_green <- st_intersection(green, angel_buffer)

angel_green_area <- sum(st_area(angel_green))

angel_cover <- (angel_green_area/angel_buffer_area)*100
print(angel_cover)

angel_blue <- st_intersection(blue, angel_buffer)

angel_blue_area <- sum(st_area(angel_blue))

angel_blue_cover <- (angel_blue_area/angel_buffer_area)*100
print(angel_blue_cover)

#Swan Ln
swan <- st_as_sf(data.frame(lon=-0.08846875235805336, lat=51.5093783969025), coords=c("lon", "lat"), crs=4326)
swan_buffer <- st_buffer(st_transform(swan, 27700), dist=200)
swan_buffer_area <- sum(st_area(swan_buffer))

swan_green <- st_intersection(green, swan_buffer)

swan_green_area <- sum(st_area(swan_green))

swan_cover <- (swan_green_area/swan_buffer_area)*100
print(swan_cover)

swan_blue <- st_intersection(blue, swan_buffer)

swan_blue_area <- sum(st_area(swan_blue))

swan_blue_cover <- (swan_blue_area/swan_buffer_area)*100
print(swan_blue_cover)

#College St
college <- st_as_sf(data.frame(lon=-0.09195147573071966, lat=51.51105473512465), coords=c("lon", "lat"), crs=4326)
college_buffer <- st_buffer(st_transform(college, 27700), dist=200)
college_buffer_area <- sum(st_area(college_buffer))

college_green <- st_intersection(green, college_buffer)

college_green_area <- sum(st_area(college_green))

college_cover <- (college_green_area/college_buffer_area)*100
print(college_cover)

college_blue <- st_intersection(blue, college_buffer)

college_blue_area <- sum(st_area(college_blue))

college_blue_cover <- (college_blue_area/college_buffer_area)*100
print(college_blue_cover)

#Cloak Ln
cloak <- st_as_sf(data.frame(lon=-0.09170862339691459, lat=51.5116593009793), coords=c("lon", "lat"), crs=4326)
cloak_buffer <- st_buffer(st_transform(cloak, 27700), dist=200)
cloak_buffer_area <- sum(st_area(cloak_buffer))

cloak_green <- st_intersection(green, cloak_buffer)

cloak_green_area <- sum(st_area(cloak_green))

cloak_cover <- (cloak_green_area/cloak_buffer_area)*100
print(cloak_cover)

cloak_blue <- st_intersection(blue, angel_buffer)

cloak_blue_area <- sum(st_area(cloak_blue))

cloak_blue_cover <- (cloak_blue_area/cloak_buffer_area)*100
print(cloak_blue_cover)

#Garlick Hill
garlick <- st_as_sf(data.frame(lon=-0.09387773628749169, lat=51.51167647602844), coords=c("lon", "lat"), crs=4326)
garlick_buffer <- st_buffer(st_transform(garlick, 27700), dist=200)
garlick_buffer_area <- sum(st_area(garlick_buffer))

garlick_green <- st_intersection(green, garlick_buffer)

garlick_green_area <- sum(st_area(garlick_green))

garlick_cover <- (garlick_green_area/garlick_buffer_area)*100
print(garlick_cover)

garlick_blue <- st_intersection(blue, garlick_buffer)

garlick_blue_area <- sum(st_area(garlick_blue))

garlick_blue_cover <- (garlick_blue_area/garlick_buffer_area)*100
print(garlick_blue_cover)

#Huggin Hill
huggin <- st_as_sf(data.frame(lon=-0.09518582739357243, lat=51.51163525590842), coords=c("lon", "lat"), crs=4326)
huggin_buffer <- st_buffer(st_transform(huggin, 27700), dist=200)
huggin_buffer_area <- sum(st_area(huggin_buffer))

huggin_green <- st_intersection(green, huggin_buffer)

huggin_green_area <- sum(st_area(huggin_green))

huggin_cover <- (huggin_green_area/huggin_buffer_area)*100
print(huggin_cover)

huggin_blue <- st_intersection(blue, huggin_buffer)

huggin_blue_area <- sum(st_area(huggin_blue))

huggin_blue_cover <- (huggin_blue_area/huggin_buffer_area)*100
print(huggin_blue_cover)

#Friday St
friday <- st_as_sf(data.frame(lon=-0.09573224518770454, lat=51.51248026110032), coords=c("lon", "lat"), crs=4326)
friday_buffer <- st_buffer(st_transform(friday, 27700), dist=200)
friday_buffer_area <- sum(st_area(friday_buffer))

friday_green <- st_intersection(green, friday_buffer)

friday_green_area <- sum(st_area(friday_green))

friday_cover <- (friday_green_area/friday_buffer_area)*100
print(friday_cover)

friday_blue <- st_intersection(blue, friday_buffer)

friday_blue_area <- sum(st_area(friday_blue))

friday_blue_cover <- (friday_blue_area/friday_buffer_area)*100
print(friday_blue_cover)

#Distaff Ln
distaff <- st_as_sf(data.frame(lon=-0.09662086403851482, lat=51.512576439574545), coords=c("lon", "lat"), crs=4326)
distaff_buffer <- st_buffer(st_transform(distaff, 27700), dist=200)
distaff_buffer_area <- sum(st_area(distaff_buffer))

distaff_green <- st_intersection(green, distaff_buffer)

distaff_green_area <- sum(st_area(distaff_green))

distaff_cover <- (distaff_green_area/distaff_buffer_area)*100
print(distaff_cover)

distaff_blue <- st_intersection(blue, distaff_buffer)

distaff_blue_area <- sum(st_area(distaff_blue))

distaff_blue_cover <- (distaff_blue_area/distaff_buffer_area)*100
print(distaff_blue_cover)

#Paternoster Row
paternoster <- st_as_sf(data.frame(lon=-0.09797862942081113, lat=51.51472666213012), coords=c("lon", "lat"), crs=4326)
paternoster_buffer <- st_buffer(st_transform(paternoster, 27700), dist=200)
paternoster_buffer_area <- sum(st_area(paternoster_buffer))

paternoster_green <- st_intersection(green, paternoster_buffer)

paternoster_green_area <- sum(st_area(paternoster_green))

paternoster_cover <- (paternoster_green_area/paternoster_buffer_area)*100
print(paternoster_cover)

paternoster_blue <- st_intersection(blue, paternoster_buffer)

paternoster_blue_area <- sum(st_area(paternoster_blue))

paternoster_blue_cover <- (paternoster_blue_area/paternoster_buffer_area)*100
print(paternoster_blue_cover)

#Gutter Ln
gutter <- st_as_sf(data.frame(lon=-0.09552802856363339, lat=51.5157914312527), coords=c("lon", "lat"), crs=4326)
gutter_buffer <- st_buffer(st_transform(gutter, 27700), dist=200)
gutter_buffer_area <- sum(st_area(gutter_buffer))

gutter_green <- st_intersection(green, gutter_buffer)

gutter_green_area <- sum(st_area(gutter_green))

gutter_cover <- (gutter_green_area/gutter_buffer_area)*100
print(gutter_cover)

gutter_blue <- st_intersection(blue, gutter_buffer)

gutter_blue_area <- sum(st_area(gutter_blue))

gutter_blue_cover <- (gutter_blue_area/gutter_buffer_area)*100
print(gutter_blue_cover)

#Noble St
noble <- st_as_sf(data.frame(lon=-0.09592542328468366, lat=51.51633754511796), coords=c("lon", "lat"), crs=4326)
noble_buffer <- st_buffer(st_transform(noble, 27700), dist=200)
noble_buffer_area <- sum(st_area(noble_buffer))

noble_green <- st_intersection(green, noble_buffer)

noble_green_area <- sum(st_area(noble_green))

noble_cover <- (noble_green_area/noble_buffer_area)*100
print(noble_cover)

noble_blue <- st_intersection(blue, noble_buffer)

noble_blue_area <- sum(st_area(noble_blue))

noble_blue_cover <- (noble_blue_area/noble_buffer_area)*100
print(noble_blue_cover)

#Little Britain
little <- st_as_sf(data.frame(lon=-0.09757571528031357, lat=51.5170897289463), coords=c("lon", "lat"), crs=4326)
little_buffer <- st_buffer(st_transform(little, 27700), dist=200)
little_buffer_area <- sum(st_area(little_buffer))

little_green <- st_intersection(green, little_buffer)

little_green_area <- sum(st_area(little_green))

little_cover <- (little_green_area/little_buffer_area)*100
print(little_cover)

little_blue <- st_intersection(blue, little_buffer)

little_blue_area <- sum(st_area(little_blue))

little_blue_cover <- (little_blue_area/little_buffer_area)*100
print(little_blue_cover)

#Wood St
wood <- st_as_sf(data.frame(lon=-0.09438551854859038, lat=51.51616237723301), coords=c("lon", "lat"), crs=4326)
wood_buffer <- st_buffer(st_transform(wood, 27700), dist=200)
wood_buffer_area <- sum(st_area(wood_buffer))

wood_green <- st_intersection(green, wood_buffer)

wood_green_area <- sum(st_area(wood_green))

wood_cover <- (wood_green_area/wood_buffer_area)*100
print(wood_cover)

wood_blue <- st_intersection(blue, wood_buffer)

wood_blue_area <- sum(st_area(wood_blue))

wood_blue_cover <- (wood_blue_area/wood_buffer_area)*100
print(wood_blue_cover)

#Aldermanbury St
aldermanbury <- st_as_sf(data.frame(lon=-0.09314366002345081, lat=51.51599064336319), coords=c("lon", "lat"), crs=4326)
aldermanbury_buffer <- st_buffer(st_transform(aldermanbury, 27700), dist=200)
aldermanbury_buffer_area <- sum(st_area(aldermanbury_buffer))

aldermanbury_green <- st_intersection(green, aldermanbury_buffer)

aldermanbury_green_area <- sum(st_area(aldermanbury_green))

aldermanbury_cover <- (aldermanbury_green_area/aldermanbury_buffer_area)*100
print(aldermanbury_cover)

aldermanbury_blue <- st_intersection(blue, aldermanbury_buffer)

aldermanbury_blue_area <- sum(st_area(aldermanbury_blue))

aldermanbury_blue_cover <- (aldermanbury_blue_area/aldermanbury_buffer_area)*100
print(aldermanbury_blue_cover)

#Basinghall Ave
basinghall <- st_as_sf(data.frame(lon=-0.09096310773563039, lat=51.51691951229938), coords=c("lon", "lat"), crs=4326)
basinghall_buffer <- st_buffer(st_transform(basinghall, 27700), dist=200)
basinghall_buffer_area <- sum(st_area(basinghall_buffer))

basinghall_green <- st_intersection(green, basinghall_buffer)

basinghall_green_area <- sum(st_area(basinghall_green))

basinghall_cover <- (basinghall_green_area/basinghall_buffer_area)*100
print(basinghall_cover)

basinghall_blue <- st_intersection(blue, basinghall_buffer)

basinghall_blue_area <- sum(st_area(basinghall_blue))

basinghall_blue_cover <- (basinghall_blue_area/basinghall_buffer_area)*100
print(basinghall_blue_cover)