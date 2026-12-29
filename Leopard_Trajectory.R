rm(list = ls())


setwd("C:\\Users\\matia\\Documents\\RiTeh\\Diplomski\\1_semestar\\Usluge_Zasnovane_Na_Lokaciji\\Seminarski_Projekt")


data <- read.csv("data.csv")

if("individual.local.identifier" %in% names(data)){
  col_id = "individual.local.identifier"
}else{
  col_id = "id"
}

names_of_single <- unique(data[[col_id]])

for(i in 1:length(names_of_single)){
  if(grepl("None", names_of_single[i])){
    names_of_single[i] <- data[data$individual.local.identifier == names_of_single[i], ]$tag.local.identifier[1]
  }
}

sorted_singles <- sort(names_of_single)

single <- select.list(choices=sorted_singles, multiple=FALSE, title="Choose a leopard", graphics=TRUE)

data_single <- data[data$individual.local.identifier == single, ]

library(ggplot2)
###Ovdje je dodan color = comments da se zna je li jedinka istraživala ili ostala oko svojeg doma
###Što dodatno može objasniti kasnije veću difuzijsku udaljenost i slične varijable
ggplot(data_single, aes(x = location.long, y = location.lat, color=individual.local.identifier)) + 
  geom_path(alpha = 0.7) +
  geom_point(size=0.8) + 
  ###coord_fixed(ratio = 1) + ###Isto kao i coord_equal()
  theme_grey() + ###Moguće koristiti neku drugu temu
  labs(title=paste("Putanja jedinke", single), color="Vrsta putanje", x = "Geo. dužina", y="Geo. širina")


library(trajr)
library(sf)

lon <- data$location.long
lat <- data$location.lat

###Pretvorba u POSIX format kako bismo lakše koristili trajr knjižnicu

data_time <- as.POSIXct(data$timestamp, format="%Y-%m-%d %H:%M:%S", tz="UTC")

name <- data$individual.local.identifier
name[grepl("None", name)] <- data$tag.local.identifier[grepl("None", name)]

coord <- data.frame(lon=lon, lat = lat, date=data_time, 
                    name=name)

pts <- st_as_sf(coord, coords=c("lon", "lat"), crs="WGS84")

utf_crs <- st_crs(sprintf("+proj=utm +zone=%d +datum=WGS84 +units=m", floor((mean(coord$lon)+180) / 6) ))

pts_utm <- st_transform(pts, utf_crs)

coords <- st_coordinates(pts_utm)

coord$X <- coords[, "X"]
coord$Y <- coords[, "Y"]

coord$seconds <- as.numeric(coord$date)
#coord$seconds <- unique(coord[, "seconds"])
coord$rel_time <- coord$seconds - min(coord$seconds)

#coord$rel_time <- coord[, "seconds"] - min(coord[, "seconds"])

trj <- TrajFromCoords(coord, xCol="X", yCol="Y", timeCol="rel_time", spatialUnits="m", timeUnits="s")

time_diff = diff(trj$time)

time_diff

for(i in sorted_singles){
  
  single <- trj[trj$name == i, ]
  
  #dx <- diff(jedinka$x)
  #dy <- diff(jedinka$y)
  
  #msd <- mean(dx^2 + dy^2)
  #dist <- mean(sqrt(dx^2 + dy^2))
  
  #variance <- msd - dist**2
  
  ###Diferencijalna udaljenost
  #diff_dist <- sqrt(variance)
  
  #cat("Diferencijalna udaljenost za jedinku:", i, diff_dist, "\n")
  cat("LEOPARD BEING OBSERVED IS:", i, "\n")
  cat("NUMBER OF OBSERVATIONS:", nrow(single), "\n", "\n")
  cat("Straightness of trajectory:", "is" , TrajStraightness(single), "\n")
  
  begin <- single$time[1] 
  end <- single$time[nrow(single)]
  
  duration <- end - begin
  days <- (duration) %/% 86400
  hours <- (duration - (days * 86400)) %/% 3600 
  minutes <- (duration - (days * 86400) - (hours * 3600)) %/% 60
  secs <- duration - days * 86400 - hours * 3600 - minutes * 60
  
  cat("Duation of travel:", days, "days", hours, "hours", minutes, "minutes", secs, "seconds", "\n")
  
  single_speed <- TrajDerivatives(single)$speed
  single_speed <- single_speed * 3.6
  
  cat("Mean travel velocity:", mean(single_speed), "km/h", "\n")
  
  step_lens <- TrajStepLengths(single)
  dx <- diff(single$x)
  dy <- diff(single$y)
  total_len <- sqrt(sum(dx)^2 + sum(dy)^2)
  muL <- median(step_lens, na.rm=TRUE)
  ###20 koraka je česta praksa uzimanja koraka po logaritamskoj funkciji 
  ###mogu se dodati varirajući koraci ovisno o količini promatranja
  ###Razlog zašto je 0.5 * medijan je kako bismo dobili precizniju fraktalnu dimneziju
  ###Praksa je također uzimati i do 5 * medijan koraka, no u ovom slučaju pošto količina promatranja ponekad
  ###iznosi 2, sigurnije je uzimati trećinu od sveukupnog puta kako nebi uzimali korake koji
  ###su toliko veliki da preskaču cijelu putanju
  steps <- TrajLogSequence(from = 0.5 * muL, to = 1/3 * total_len, length.out = 20)
  
  cat("Fractal dimension:", TrajFractalDimension(single, steps), '\n')
  
  cat("\n")
}

###OVDJE SAM STAO, PITANJE JE SAD ŠTO JE UOPĆE OVDJE DOBIVENO, ZAŠTO SE KORISTILO 20 KORAKA ITD.
###PROBLEM: NEMAM DIFUZIJSKU UDALJENOST ZASAD
###CALC_SPEED JE BESKORISTAN, TJ. VEĆ GA TrajDerivatives RAČUNA

fractal_d <- data.frame(steps = log(steps), length = log(vals$pathlength))

ggplot(fractal_d, aes(x = steps, y=length)) + labs(x="Log(δ)", y="Log(L(δ))") +
  geom_point() + theme_classic()

plot(trj)
