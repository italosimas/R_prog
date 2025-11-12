library(tidyr)
library(dplyr)

michelim <- read.csv("michelin.csv")
glimpse(michelim)
head(michelim)


degrees_to_radians <- function(degrees) {
  radians <- degrees * pi / 180
  return(radians)
}

michelin <- michelim %>% 
  mutate(latitudeR = degrees_to_radians(Latitude),
         longitudeRad = degrees_to_radians(Longitude))

glimpse(michelin)

harvesine_distance <- function(lat1,lat2,long1,long2,r){
  A <- (sin((lat2-lat1)/2))^2
  B <- (sin((long2-long1)/2))^2
  aux <- A + cos(lat1)*cos(lat2)*B
  
  raiz  <- (aux)^(1/2)
  d  <- 2*r*asin(raiz)
  return(d)
}

raioTerra = 6371

inicio <- michelin %>% 
  filter(Name == "Les Pêcheurs")
glimpse(inicio)


