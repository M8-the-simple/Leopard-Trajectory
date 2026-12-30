rm(list = ls())

#install.packages("trajr")
#install.packages("move2")

setwd("C:/Users/karlo/Documents/Usluge zasnovane na lokaciji/Seminar/Leopard-Trajectory")


library(move2)
library(trajr)
library(sf)
library(ggplot2)
library(tcltk)
# LOGIN ZA MOVEBANK: 
# Unos Movebank pristupnih podataka
#### Ljepse napravit, da se oboje upisuje u GUI prozoru
#### Dodat feedback
username <- readline("Movebank username: ")
# Pokrece unos lozinke
movebank_store_credentials(username)


study_id <- 1283461962

study_info <- movebank_download_study_info(
  id = study_id
)

print(study_info)

study_info[, c(
  "name",
  "number_of_individuals",
  "number_of_tags",
  "number_of_deployed_locations",
  "sensor_type_ids",
  "i_can_see_data",
  "there_are_data_which_i_cannot_see",
  "i_have_download_access",
  "study_permission",
  "timestamp_first_deployed_location",
  "timestamp_last_deployed_location"
)]

# Preuzimanje podataka studije
gps_data <- movebank_download_study(
  study_id = study_id,
  sensor_type_id = "gps",
  'license-md5' = '6689e2d182922c940ad76459859ad2fc' # <- Potrebno prihvatit CC0 licencu kako bi preuzelo
)

gps_data_df <- as.data.frame(gps_data)

cat("Broj GPS opažanja:", nrow(gps_data_df), "\n")

cat("\nNazivi stupaca:\n")
print(names(gps_data_df))

cat("\nPrvih 10 opažanja:\n")
print(head(gps_data_df, 10))





# Prilagodba podataka novoj strukturi
names(gps_data_df)[names(gps_data_df) == "individual_local_identifier"] <- "individual.local.identifier"

# Izdvajanje geografskih koordinata iz geometry stupca
coordinates <- st_coordinates(gps_data_df$geometry)

gps_data_df$location.long <- coordinates[, 1]
gps_data_df$location.lat <- coordinates[, 2]

# Korištenje prilagođenih podataka u ostatku programa
data <- gps_data_df




# Odabir stupca s identifikatorima jedinki
# GUI ZA ODABIR JEDINKE I DATUMSKOG RASPONA

col_id <- "individual.local.identifier"

# Dohvat i sortiranje imena jedinki
names_of_single <- sort(unique(as.character(data[[col_id]])))
names_of_single <- names_of_single[!is.na(names_of_single)]

# Varijable za odabir
selected_singles <- character()
start_date <- NULL
end_date <- NULL

# GUI prozor
window <- tcltk::tktoplevel()
tcltk::tkwm.title(window, "Odabir podataka za analizu")
tcltk::tkwm.geometry(window, "420x520")

# Podrska za zatvaranje prozora
selection_finished <- FALSE
tcltk::tkwm.protocol(window, "WM_DELETE_WINDOW", function() {
  selection_finished <<- TRUE
  tcltk::tkdestroy(window)
})

# Odabir jedinke
tcltk::tkpack(
  tcltk::tklabel(window, text = "Odaberi jedinku"),
  pady = 5
)

leopard_list <- tcltk::tklistbox(
  window,
  selectmode = "single",
  height = 10,
  width = 35,
  exportselection = FALSE
)

for (name in names_of_single) {
  tcltk::tkinsert(leopard_list, "end", name)
}

tcltk::tkpack(leopard_list, padx = 15, pady = 5)

# Početni datum
tcltk::tkpack(
  tcltk::tklabel(window, text = "Početni datum"),
  pady = 5
)

start_entry <- tcltk::ttkcombobox(
  window,
  values = character(),
  state = "readonly",
  width = 20
)

tcltk::tkpack(start_entry, pady = 5)

# Završni datum
tcltk::tkpack(
  tcltk::tklabel(window, text = "Završni datum"),
  pady = 5
)

end_entry <- tcltk::ttkcombobox(
  window,
  values = character(),
  state = "readonly",
  width = 20
)

tcltk::tkpack(end_entry, pady = 5)

# Ažuriranje datuma nakon odabira jedinke
update_dates_DEBUG <- function() {
  print("Odabir jedinke registriran.")
}

update_dates_DEBUG2 <- function() {
  
  selected_indices <- as.integer(
    tcltk::tkcurselection(leopard_list)
  )
  
  print(selected_indices)
  
  if (length(selected_indices) == 0) {
    return()
  }
  
  selected_name <- names_of_single[selected_indices + 1]
  
  print(selected_name)
}

update_dates <- function() {
  
  selected_indices <- as.integer(
    tcltk::tkcurselection(leopard_list)
  )
  
  if (length(selected_indices) == 0) {
    return()
  }
  
  selected_name <- names_of_single[selected_indices + 1]
  
  individual_data <- data[
    data[[col_id]] == selected_name,
  ]
  
  individual_dates <- as.Date(
    as.POSIXct(
      individual_data$timestamp,
      origin = "1970-01-01",
      tz = "UTC"
    )
  )
  
  available_dates <- sort(unique(individual_dates))
  available_dates <- as.character(available_dates)
  
  tcltk::tkconfigure(start_entry, values = available_dates)
  tcltk::tkconfigure(end_entry, values = available_dates)
  
  tcltk::tkset(start_entry, "")
  tcltk::tkset(end_entry, "")
  
  print(available_dates)
}

update_dates_OLD <- function() {
  
  selected_indices <- as.integer(
    tcltk::tkcurselection(leopard_list)
  )
  
  if (length(selected_indices) == 0) {
    return()
  }
  
  selected_name <- names_of_single[selected_indices + 1]
  
  individual_data <- data[
    data[[col_id]] == selected_name,
  ]
  
  individual_dates <- as.Date(
    as.POSIXct(
      individual_data$timestamp,
      origin = "1970-01-01",
      tz = "UTC"
    )
  )
  
  available_dates <- sort(unique(individual_dates))
  available_dates <- as.character(available_dates)
  
  tcltk::tkconfigure(start_entry, values = available_dates)
  tcltk::tkconfigure(end_entry, values = available_dates)
  
  # Poništavanje prethodnog odabira datuma
  tcltk::tkset(start_entry, "")
  tcltk::tkset(end_entry, "")
}

# Reakcija na odabir jedinke
tcltk::tkbind(
  leopard_list,
  "<<ListboxSelect>>",
  update_dates
)

# Gumb za potvrdu
confirm_button <- tcltk::tkbutton(
  window,
  text = "Potvrdi odabir",
  command = function() {
    
    selected_indices <- as.integer(
      tcltk::tkcurselection(leopard_list)
    )
    
    if (length(selected_indices) == 0) {
      tcltk::tkmessageBox(
        title = "Upozorenje",
        message = "Odaberi jedinku.",
        icon = "warning"
      )
      return()
    }
    
    start_text <- tcltk::tclvalue(start_entry)
    end_text <- tcltk::tclvalue(end_entry)
    
    if (!nzchar(start_text) || !nzchar(end_text)) {
      tcltk::tkmessageBox(
        title = "Upozorenje",
        message = "Odaberi početni i završni datum.",
        icon = "warning"
      )
      return()
    }
    
    selected_singles <<- names_of_single[selected_indices + 1]
    start_date <<- as.Date(start_text)
    end_date <<- as.Date(end_text)
    
    if (end_date < start_date) {
      tcltk::tkmessageBox(
        title = "Greška",
        message = "Završni datum ne može biti prije početnog.",
        icon = "error"
      )
      return()
    }
    
    if (as.integer(end_date - start_date) + 1 < 10) {
      tcltk::tkmessageBox(
        title = "Greška",
        message = "Odabrano razdoblje mora obuhvaćati barem 10 kalendarskih dana.",
        icon = "error"
      )
      return()
    }
    
    # Zatvaranje nakon confirm
    selection_finished <<- TRUE
    tcltk::tkdestroy(window)
  }
)

tcltk::tkpack(confirm_button, pady = 15)

# Čekanje na završetak odabira
while (!selection_finished) {
  tcltk::tcl("update")
  Sys.sleep(0.05)
}

# Provjera odabira
if (length(selected_singles) == 0) {
  stop("Nije odabrana nijedna jedinka.")
}

# Izdvajanje opažanja odabrane jedinke
data_single <- data[data[[col_id]] == selected_singles, ]

data_single <- data_single[order(data_single$timestamp), ]

data_single$date <- as.POSIXct(
  data_single$timestamp,
  origin = "1970-01-01",
  tz = "UTC"
)

# Izdvajanje opažanja unutar odabranog razdoblja
data_period <- data_single[
  as.Date(data_single$date) >= start_date &
    as.Date(data_single$date) <= end_date,
]

cat("\nOdabrana jedinka:", selected_singles, "\n")
cat("Početni datum:", as.character(start_date), "\n")
cat("Završni datum:", as.character(end_date), "\n")
cat("Broj opažanja:", nrow(data_period), "\n")
cat(
  "Broj kalendarskih dana:",
  as.integer(end_date - start_date) + 1,
  "\n"
)


# Broj opažanja po danu
observations_per_day <- table(as.Date(data_period$date))

print(observations_per_day)




library(ggplot2)
###Ovdje je dodan color = comments da se zna je li jedinka istraživala ili ostala oko svojeg doma
###Što dodatno može objasniti kasnije veću difuzijsku udaljenost i slične varijable
ggplot(data_period, aes(x = location.long, y = location.lat, color=individual.local.identifier)) + 
  geom_path(alpha = 0.7) +
  geom_point(size=0.8) + 
  ###coord_fixed(ratio = 1) + ###Isto kao i coord_equal()
  theme_grey() + ###Moguće koristiti neku drugu temu
  labs(title=paste("Putanja jedinke", selected_singles), color="Vrsta putanje", x = "Geo. dužina", y="Geo. širina")


library(trajr)
library(sf)

lon <- data_period$location.long
lat <- data_period$location.lat


### Vrijeme je već pretvoreno u POSIXct
data_time <- data_period$date
###Pretvorba u POSIX format kako bismo lakše koristili trajr knjižnicu
#data_time <- as.POSIXct(data$timestamp, format="%Y-%m-%d %H:%M:%S", tz="UTC")

name <- data_period$individual.local.identifier
#### MORAM RJESIT - modebank_download ne vraca odasiljac pa treba povezat "rucno"
#name[grepl("None", name)] <- data$tag.local.identifier[grepl("None", name)]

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

# S ovim se sad racuna samo za izabranu jedinku
# Jos bi probao omogucit i izbor vise jedinki za koje bi se onda racunalo
for(i in selected_singles){
  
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
  
  # Difuzijska udaljenost (MISLIM)
  # Kad budemo dodali odabir vremenskog rangea, ovisno kako bude implementirano
  # možda bude potebno dodati i pocetni i krajnji indeks u TrajDistance
  diffusion_distance <- TrajDistance(single) / 1000
  cat("Diffusion distance:", diffusion_distance, "km", "\n")
  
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


##### KARLO:
# Mislim da je na kraju difuzijska udaljenost samo trajDistance(trajektorij koji se gleda, pocetni, krajnji index)
# https://www.rdocumentation.org/packages/trajr/versions/1.5.1/topics/TrajDistance
# Tako barem nalazim u dokumentaciji paketa.
# Znaci zapravo samo udaljenost između pocetne i krajnje tocke putanje.
# Problem je sto to ima onako 5 potpuno razlicitih definicija, ali valjda ova ima najvise smisla
# s obzirom na paket i podatke koji su nam dostupni

fractal_d <- data.frame(steps = log(steps), length = log(vals$pathlength))

ggplot(fractal_d, aes(x = steps, y=length)) + labs(x="Log(δ)", y="Log(L(δ))") +
  geom_point() + theme_classic()

plot(trj)
