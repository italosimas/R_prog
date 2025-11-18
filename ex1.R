library(tidyr)
library(dplyr)

michelim <- read.csv("michelin.csv")
glimpse(michelim)


degrees_to_radians <- function(degrees) {
  radians <- degrees * pi / 180
  return(radians)
}

michelin <- michelim %>% 
  mutate(latitudeR = degrees_to_radians(Latitude),
         longitudeRad = degrees_to_radians(Longitude))

glimpse(michelin)

harvesine_distance <- function(lat1,lat2,long1,long2,r = 6371 ){
  A <- (sin((lat2-lat1)/2))^2
  B <- (sin((long2-long1)/2))^2
  aux <- A + cos(lat1)*cos(lat2)*B
  
  raiz  <- (aux)^(1/2)
  d  <- 2*r*asin(raiz)
  return(d)
}


inicio <- michelin %>% 
  filter(Name == "Divellec",Location == "Paris, France")
glimpse(inicio)

latitude_inicial = inicio$latitudeR
longitude_inicial = inicio$longitudeRad

michelin_dist <- michelin %>%
  mutate(distancia = harvesine_distance(latitude_inicial,latitudeR,
                                        longitude_inicial,longitudeRad)) %>%
  filter(distancia != 0.0)

michelin_dist_estrela <-michelin_dist %>% 
  filter(grepl("1 Star|2 Stars|3 Stars",Award) & Location != "Paris, France") %>%
  mutate(Estrela = as.numeric(substr(Award,1,1))) 

#questão A : abre o michelin_A e ve a menor distancia
michelin_A <- michelin_dist_estrela %>%
  filter(Estrela == 1) %>%
  arrange(distancia)


#questão B:
michelin_B <- michelin_dist %>%
  filter(grepl("1 Star|2 Stars|3 Stars",Award) & distancia <= 1000.0) %>%
  summarise(total = n() + 1)#a professora ta contando o proprio restaurante
glimpse(michelin_dist)

#questão C: Vê quantas observações
michelin_C <- michelin_dist_estrela %>%
  filter(nchar(Price)<= 4 & distancia <= 3000)

#Questão D: Abre e ve o menor
michelin_D <- michelin_dist_estrela %>%
  filter(grepl("Modern Cuisine",Cuisine)) %>%
  arrange(distancia)
View(michelin_D)
