#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### Usuniêcie wszystkich bibliotek, zmiennych oraz ustalenie seed, by stan by³ odtwarzalny za ka¿dym razem ####
#restartowanie sesji
#.rs.restartR()

#od³¹czeni wszytkich pakietów
detachAllPackages <- function() {
  basic.packages <- c("package:stats","package:graphics","package:grDevices","package:utils","package:datasets","package:methods","package:base")
  package.list <- search()[ifelse(unlist(gregexpr("package:",search()))==1,TRUE,FALSE)]
  package.list <- setdiff(package.list,basic.packages)
  if (length(package.list)>0)  for (package in package.list) detach(package, character.only=TRUE)
}

detachAllPackages() #wywo³anie funkcji 

#usuniêcie zmiennych
gc(reset = TRUE)
rm(list = ls())

#ustalenie seed
set.seed(1)

Sys.setenv(LANGUAGE='en')


library(dplyr)
library(ggplot2)
library(tidyr)
library(purrr)


# +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#### THEME ####


C1 <- "#993404"
C2 <- "#d95f0e"
C3 <- "#fec44f"

FILL_COL <- "#dedfe0"
TEXT_COL <- "#4e4d47"
TEXT_BASE_SIZE <- 12


THEME <-
  theme(
    axis.line = element_blank(),
    axis.text.x = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE,  hjust = 0.5,  color = TEXT_COL),
    axis.text.y = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE,  hjust = 0.0,  color = TEXT_COL),
    axis.ticks = element_blank(),
    axis.title.x = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE, hjust = 0.5,  color = TEXT_COL),
    axis.title.y = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE, hjust = 0.5,  color = TEXT_COL),
    
    
    #panel.border = element_blank(),
    # panel.grid.major=element_blank(),
    #panel.grid.minor = element_blank(),
    
    #tlo
    plot.background  = element_rect(fill = FILL_COL,  color = NA), 
    panel.background = element_rect(fill = FILL_COL,  color = NA),
    text = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE - 2, color = TEXT_COL),
    
    # legenda
    legend.position = "bottom",# "none",
    legend.key.width = unit(0.9, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.title.align = 0.5,
    legend.title = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE, hjust = 0, color = TEXT_COL),#element_blank(),
    legend.background = element_rect(fill = FILL_COL, color = NA),
    legend.key = element_rect(fill = FILL_COL),
    legend.text       = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE, hjust = 0, color = TEXT_COL),
    legend.direction = "horizontal",
    
    strip.text = element_text(size = TEXT_BASE_SIZE, color = TEXT_COL), 
    
    # tytuy
    plot.title    = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE + 2, hjust = 0.0,  color = TEXT_COL, face="bold"),
    plot.subtitle = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE,  hjust = 0.01, face = "italic", color = TEXT_COL),
    plot.caption  = element_text(family = "Ubuntu", size = TEXT_BASE_SIZE - 2,  hjust = 0.99, color = TEXT_COL),
  )  


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 

MAIN_PATH <- dirname(rstudioapi::getSourceEditorContext()$path)
OUT_PATH <- paste0(MAIN_PATH, "\\CHARTS\\")


CAR_MIN <- 1.0
CAR_MAX <- 5
BUS_MIN <- 50 
BUS_MAX <- 100
TRAM_MIN <- 0
TRAM_MAX <- 253



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### funkcja - symulacja #### 
# Function to simulate one crossing
simulate_passanger_crossing <- function(
    vechicles_per_hour, 
    passenger_values,
    probabilities, 
    n) {
  
  replicate(n, {
    sum(
      sample(
        passenger_values, 
        size = vechicles_per_hour, 
        replace = TRUE, 
        prob = probabilities
      )
    )
  }
  )
  
}


#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### Auta, n pasazerow #### 
set.seed(123)  # for reproducibility

# Parameters
lambda <- 1.2
n <- 100  # number of samples

# Generate Poisson samples
samples <- rpois(n, lambda)

# Truncate to values between 1 and 5
truncated <- samples[samples >= CAR_MIN & samples <= CAR_MAX]

# Optional: check distribution
rozklad_pasazerow_auta <- data.frame(table(truncated) / length(truncated)) %>%
  mutate(
    Freq = Freq * 100,
    Freq = round(Freq),
    n_pasazerow = as.numeric(levels(truncated))
    
  )

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### tramwaje , n pasazerow #### 
# na podstawie KRB

rozklad_pasazerow_tramwaje <- data.frame(
  n_pasazerow = c(
    0, 10, 12, 14, 18, 20, 21, 23, 29, 35, 36, 52, 62, 84, 108, 125, 127, 130,
    134, 140, 158, 179, 193, 200, 207, 219, 235, 244, 253
  ),
  COUNT = c(
    2, 251, 11, 4, 471, 107, 60, 106, 5, 58, 192, 9, 166, 15, 53, 192, 65, 6,
    194, 18, 11, 214, 44, 6, 100, 61, 9, 3, 15
  )
) %>%
  mutate(
    Freq = COUNT / sum(COUNT),
    Freq = Freq * 100,
    Freq = round(Freq),
  )

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### Wczytanie danych ####
PATH <- MAIN_PATH
setwd(PATH)



auta_raw <- read.csv(
  paste0(getwd(), "\\DANE\\", 'sk175 natężenia - czerwiec 2025', ".csv"), 
  encoding = "UTF-8",
  sep = ";"
)

kz_raw <- read.csv(
  paste0(getwd(), "\\DANE\\", 'KZ - wyszynskiego', ".csv"), 
  encoding = "UTF-8", 
  sep = ";"
) %>%
  filter(nazwa == "Tramwaje")




#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### obr?bka danych  - kz ####

kz <- kz_raw  %>% 
  mutate(
    category = "Komunikacja zbiorowa (tramwaje)",
    nazwa_2 = "Nowowiejska",
    day_period_text = case_when(
      pora.dnia == "szczyt poranny [7:00 - 9:59]"  ~ "szczyt poranny\n[7:00 - 9:59]",
      pora.dnia == "szczyt popołudniowy [15:00 - 17:59]" ~ paste0("szczyt popołudniowy\n[15:00 - 17:59]")
    ),
    day_period_2 = factor(day_period_text, levels = c("szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popołudniowy\n[15:00 - 17:59]"))),
    day_period = factor(day_period_text, levels = c("szczyt poranny\n[7:00 - 9:59]", "reszta dzien", paste0("szczyt popołudniowy\n[15:00 - 17:59]"), "noc")),
    x = case_when(
      day_period_2 == "szczyt poranny\n[7:00 - 9:59]" ~ 1,
      T ~ 2
    ),
  ) 


# unused - v2
# kz_repeted <- rozklad_pasazerow_tramwaje %>%
#   mutate(data = map2(
#     Freq, n_pasazerow, ~ kz %>%
#       slice(rep(1:n(), each = .x)) %>%
#       mutate(n_pasazerow = .y))
#   ) %>%
#   pull(data) %>%
#   bind_rows() %>%
#   mutate(
#     n_pasazerow_min = Liczba * n_pasazerow - 10,
#     n_pasazerow_min = ifelse(n_pasazerow_min <= 0, 0, n_pasazerow_min),
#     n_pasazerow_max = Liczba * n_pasazerow + 10,
#   )


n_experiments <- 5000
# Run simulation for each crossing
kz_sim <- kz %>%
  mutate(
    simulation = map(
      Liczba, ~ simulate_passanger_crossing(
        .x, 
        rozklad_pasazerow_tramwaje$n_pasazerow, 
        rozklad_pasazerow_tramwaje$Freq / 100, 
        n_experiments
        )
      )
    ) %>% select(day_period_2, x, category, simulation) %>%
  unnest(simulation)



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### obr?bka danych  - auta ####


auta <- auta_raw %>%
  mutate(
    date = as.Date(paste0(rok, "-", miesiac, "-", dzien)),
    week_day_text = weekdays(date),
    weekday_type = ifelse(week_day_text  %in% c('Satarday', 'Sunday'), "weekend", "weekday") ,
    
    day_period_text = case_when(
      #godzina  %in% c(19, 20, 21, 22, 23, 2, 0, 1, 2, 3, 4, 5, 6) ~ "noc",
      godzina  %in% c(7, 8, 9) ~ "szczyt poranny\n[7:00 - 9:59]",
      godzina  %in% c(15, 16, 17) ~ paste0("szczyt popołudniowy\n[15:00 - 17:59]"),
      godzina  %in% c(10, 11, 12, 13, 14, 18) ~ "reszta dnia",
      T ~ "reszta dnia"),
    day_period_2 = factor(day_period_text, levels = c("szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popołudniowy\n[15:00 - 17:59]"))),
    day_period = factor(day_period_text, levels = c("szczyt poranny\n[7:00 - 9:59]", "reszta dnia", paste0("szczyt popołudniowy\n[15:00 - 17:59]"), "noc")),
    x = case_when(
      day_period_2 == "szczyt poranny\n[7:00 - 9:59]" ~ 1,
      T ~ 2
    ),
    nazwa_2 = "Nowowiejska"
  )



auta_agg <- auta %>% 
  filter(
    !dzien %in% c(1, 6),
    weekday_type == "weekday",
    day_period %in% c("szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popołudniowy\n[15:00 - 17:59]"))
  ) %>%
  group_by(x, nazwa, nazwa_2, date, weekday_type, day_period_2) %>%
  summarise(liczba_pojazdow = sum(liczba_pojazdow)) %>%
  
  merge(kz %>% select(day_period_2, Liczba), by = c("day_period_2")) %>%
  mutate(
    liczba_aut = liczba_pojazdow, # - Liczba, gdyby byly autobusy
    category = "Transport indywidualny (auta)"
  ) 



n_experiments <- 177
# Run simulation for each crossing
auta_sim <- auta_agg %>%
  mutate(
    simulation = map(
      liczba_aut, ~ simulate_passanger_crossing(
        .x, 
        rozklad_pasazerow_auta$n_pasazerow, 
        rozklad_pasazerow_auta$Freq / 100, 
        n_experiments
      )
    )
  ) %>% select(day_period_2, x, category, simulation) %>%
  unnest(simulation)


# v -2 unused
#auta_repeted <- rozklad_pasazerow_auta %>%
#  mutate(data = map2(
#    Freq, n_pasazerow, ~ auta_agg %>%
#      slice(rep(1:n(), each = .x)) %>%
#      mutate(n_pasazerow = .y))
#  ) %>%
#  pull(data) %>%
#  bind_rows() %>%
#  mutate(
#    n_pasazerow_min = liczba_pojazdow * n_pasazerow - 10,
#    n_pasazerow_min = ifelse(n_pasazerow_min <= 0, 0, n_pasazerow_min),
#    n_pasazerow_max = liczba_pojazdow * n_pasazerow + 10,
#  )

t <- auta %>%
  filter(day_period != "reszta dnia") %>%
  group_by(x,  nazwa, date, weekday_type, day_period) %>%
  summarise(liczba_pojazdow = sum(liczba_pojazdow)) %>%
  group_by(x, nazwa, weekday_type, day_period) %>%
  summarise(
    mediana = median(liczba_pojazdow),
    avg = mean(liczba_pojazdow),
  ) 






#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### FINAL ####

w <- ggplot() +
  
  geom_boxplot(data = kz_sim %>% filter(x == 1),
               aes(x = x + 0.1, y = simulation, fill = category),
               position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6) +
  geom_boxplot(data = kz_sim %>% filter(x == 2),
               aes(x = x + 0.1, y = simulation, fill = category),
               position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6) +
  geom_boxplot(data = auta_sim  %>% filter(x == 1),
               aes(x = x - 0.1, y = simulation, fill = category),
               position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6) +
  geom_boxplot(data = auta_sim  %>% filter(x == 2),
               aes(x = x - 0.1, y = simulation, fill = category),
               position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6) +
  
  coord_cartesian(y = c(0, 4 * 1000), x = c(0.5, 2.5)) +
  scale_x_continuous(
    breaks = c(1, 2),
    labels = c(
      "szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popołudniowy\n[15:00 - 17:59]")
    )
  ) + 
  labs(
    title = "Na ulicy Nowowiejskiej wielokrotnie wiecej os?b porusza sie tramwajem niz samochodami",
    subtitle = "Likwidacja wydzielonego torowiska stoi w sprzecznosci z politykami miejskimi",
    y = paste0("Liczba pasazer?w przejezdzajacych Nowowiejska\n[3 godziny]"),
    x = NULL, 
    color = NULL,
    caption = paste0(
      "Autor: WroData (Krzysztof Karabon)",
      "\n",   
      "Dane: MPK Wroclaw; ITS (ZDIUM) | Czerwiec 2025, dni robocze",
      "\n",    
      "Zalozenia: ", 
      "liczba pasazer?w: w aucie - ", CAR_MIN, "-", CAR_MAX," (rozklad poissona ze srednia 1.2); ",
      "w tramwaju - ", TRAM_MIN, "-", TRAM_MAX, " (rozklad zgodnie z KRB), ",
      "\n", 
      "liczba przejazd?w tramwaj?w w szczycie na trasie Wyszynskiego -> Nowowiejska na podstawie rozkladu: linia 1 - 15, linia 76 - 15;",
      ""
      )) +
  scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
  THEME +
  scale_fill_manual(
    values = c("Komunikacja zbiorowa (tramwaje)" = C1, "Transport indywidualny (auta)" = C2),
    labels = c("Komunikacja zbiorowa (tramwaje)", "Transport indywidualny (auta)")
  ) + 
  guides(
    alpha = FALSE,
    colour = guide_legend(override.aes = list(alpha = 1), reverse = TRUE)
  )




plot(w)


# save
png(filename = paste0(OUT_PATH, "_FINAL_v3 boxplot ", "do miasta, szczyt poranny KZ vs TI - ",  Sys.Date(), " .png", sep=""),
    bg = FILL_COL, width = 10.1, height = 7, units = 'in', res = 500
)
plot(w)
dev.off()



##############################
### V4 ####

install.packages(c("gghalves"))
library(gghalves)


w <- ggplot() +
  
  geom_half_violin(
    data = kz_sim %>% filter(x == 1),
    side = "r",
    aes(x = x, y = simulation, fill = category),
    trim = T, position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6
  ) +
  geom_half_violin(
    data = auta_sim  %>% filter(x == 1),
    side = "r",
    aes(x = x, y = simulation, fill = category),
    trim = T, position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6
  ) +
  
  geom_half_violin(
    data = kz_sim %>% filter(x == 2),
    side = "r",
    aes(x = x, y = simulation, fill = category),
    trim = T, position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6
  ) +
  geom_half_violin(
    data = auta_sim  %>% filter(x == 2),
    side = "r",
    aes(x = x, y = simulation, fill = category),
    trim = T, position = position_dodge(width = 0.75), width = 0.2, alpha = 0.6
  ) +
  
  
  
  coord_flip() +
  coord_cartesian(y = c(0, 4 * 1000), x = c(0.5, 2.5)) +
  scale_x_continuous(
    breaks = c(1, 2),
    labels = c(
      "szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popołudniowy\n[15:00 - 17:59]")
    )
  ) + 
  labs(
    title = "Na ulicy Nowowiejskiej wielokrotnie wiecej osób porusza się tramwajem nię samochodami",
    subtitle = "Likwidacja wydzielonego torowiska stoi w sprzeczności z politykami miejskimi",
    y = paste0("Liczba pasazerów przejezdżajacych ulicą Nowowiejską\n[3 godziny]"),
    x = NULL, 
    color = NULL,
    fill = NULL,
    caption = paste0(
      "Autor: WroData (Krzysztof Karabon)",
      "\n",   
      "Dane: MPK Wroclaw; ITS (ZDIUM) | Czerwiec 2025, dni robocze",
      "\n",    
      "Założenia: ", 
      "liczba pasazerów: w aucie - ", CAR_MIN, "-", CAR_MAX," (rozkład poissona ze średnia 1.2); ",
      "w tramwaju - ", TRAM_MIN, "-", TRAM_MAX, " (rozkład zgodnie z KRB), ",
      "\n", 
      "liczba przejazdów tramwajów w szczycie na trasie Wyszynskiego -> Nowowiejska na podstawie rozkladu: linia 1 - 15, linia 76 - 15;",
      ""
    )) +
  scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
  THEME +
  scale_fill_manual(
    values = c("Komunikacja zbiorowa (tramwaje)" = C1, "Transport indywidualny (auta)" = C2),
    labels = c("Komunikacja zbiorowa (tramwaje)", "Transport indywidualny (auta)")
  ) + 
  guides(
    alpha = FALSE,
    colour = guide_legend(override.aes = list(alpha = 1), reverse = TRUE)
  )




plot(w)




##############################
### V5 ####

library(ggridges)

bandwidth = 100
scale = 500
w <- ggplot() +
  
  
  geom_density_ridges_gradient(
    data = kz_sim %>% filter(x == 1),
    aes(x = simulation, y = x, fill = category),
    alpha = 0.6,
    bandwidth = bandwidth,
    scale = scale
  ) +
  geom_density_ridges_gradient(
    data = auta_sim  %>% filter(x == 1),
    aes(x = simulation, y = x, fill = category),
    alpha = 0.6,
    bandwidth = bandwidth,
    scale = scale / 2
  ) +
  
  geom_density_ridges_gradient(
    data = kz_sim %>% filter(x == 2),
    aes(x = simulation, y = x, fill = category),
    alpha = 0.6,
    bandwidth = bandwidth,
    scale = scale
  ) +
  geom_density_ridges_gradient(
    data = auta_sim  %>% filter(x == 2),
    aes(x = simulation, y = x, fill = category),
    alpha = 0.6,
    bandwidth = bandwidth,
    scale = scale / 2
  ) +
  

  coord_cartesian(x = c(0, 4 * 1000), y = c(0.95, 2.95)) +
  scale_y_continuous(
    breaks = c(1, 2),
    labels = c(
      "szczyt poranny\n[7:00 - 9:59]", "szczyt popołudniowy\n[15:00 - 17:59]"
    )
  ) + 
  labs(
    title = "Na ulicy Nowowiejskiej wielokrotnie wiecej osób porusza się tramwajem nię samochodami",
    subtitle = "Likwidacja wydzielonego torowiska stoi w sprzeczności z politykami miejskimi",
    x = paste0("Liczba pasazerów przejezdżajacych ulicą Nowowiejską\n[3 godziny]"),
    y = NULL, 
    color = NULL,
    fill = NULL,
    caption = paste0(
      "Autor: WroData (Krzysztof Karabon)",
      "\n",   
      "Dane: MPK Wroclaw; ITS (ZDIUM) | Czerwiec 2025, dni robocze",
      "\n",    
      "Założenia: ", 
      "liczba pasazerów: w aucie - ", CAR_MIN, "-", CAR_MAX," (rozkład poissona ze średnia 1.2); ",
      "w tramwaju - ", TRAM_MIN, "-", TRAM_MAX, " (rozkład zgodnie z KRB), ",
      "\n", 
      "liczba przejazdów tramwajów w szczycie na trasie Wyszynskiego -> Nowowiejska na podstawie rozkladu: linia 1 - 15, linia 76 - 15;",
      ""
    )) +
  scale_x_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
  THEME +
  scale_fill_manual(
    values = c("Komunikacja zbiorowa (tramwaje)" = C1, "Transport indywidualny (auta)" = C2),
    labels = c("Komunikacja zbiorowa (tramwaje)", "Transport indywidualny (auta)")
  ) + 
  guides(
    alpha = FALSE,
    colour = guide_legend(override.aes = list(alpha = 1), reverse = TRUE)
  ) + 
   theme(panel.grid.minor.y = element_blank())




plot(w)


# save
png(filename = paste0(OUT_PATH, "_FINAL_v5 geom_density_ridges_gradient ", "do miasta, szczyt poranny KZ vs TI - ",  Sys.Date(), " .png", sep=""),
    bg = FILL_COL, width = 10.1, height = 7, units = 'in', res = 500
)
plot(w)
dev.off()




  
