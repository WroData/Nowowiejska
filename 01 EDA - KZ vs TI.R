#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### UsuniÃªcie wszystkich bibliotek, zmiennych oraz ustalenie seed, by stan byÂ³ odtwarzalny za kaÂ¿dym razem ####
#restartowanie sesji
#.rs.restartR()

#odÂ³Â¹czeni wszytkich pakietÃ³w
detachAllPackages <- function() {
  basic.packages <- c("package:stats","package:graphics","package:grDevices","package:utils","package:datasets","package:methods","package:base")
  package.list <- search()[ifelse(unlist(gregexpr("package:",search()))==1,TRUE,FALSE)]
  package.list <- setdiff(package.list,basic.packages)
  if (length(package.list)>0)  for (package in package.list) detach(package, character.only=TRUE)
}

detachAllPackages() #wywoÂ³anie funkcji 

#usuniÃªcie zmiennych
gc(reset = TRUE)
rm(list = ls())

#ustalenie seed
set.seed(1)

Sys.setenv(LANGUAGE='en')


library(dplyr)
library(ggplot2)
library(tidyr)
library(lubridate)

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


ą <- intToUtf8(261)
ę <- intToUtf8(281)
ć <- intToUtf8(0x0107)
ł <- intToUtf8(322)
ń <- intToUtf8(324)
ó <- intToUtf8(243)
ś <- intToUtf8(0x015B)
ż <- intToUtf8(380)
źi <- intToUtf8(378)

CAR_MIN <- 1.1
CAR_MAX <- 1.5
BUS_MIN <- 50 
BUS_MAX <- 100
TRAM_MIN <- 50
TRAM_MAX <- 250

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### Wczytanie danych ####
PATH <- MAIN_PATH
setwd(PATH)


auta <- read.csv(
  paste0(getwd(), "\\DANE\\", 'sk175 natężenia - czerwiec 2025', ".csv"), 
  encoding = "UTF-8",
  sep = ";"
  )

kz <- read.csv(
  paste0(getwd(), "\\DANE\\", 'KZ - wyszynskiego', ".csv"), 
  encoding = "UTF-8", 
  sep = ";"
  ) %>%
  filter(nazwa == "Tramwaje")
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### obróbka danych ####


kz <- kz  %>% 
  mutate(
    x = 1,
    category = "Komunikacja zbiorowa (tramwaje)",
    min = Liczba * TRAM_MIN,
    max = Liczba * TRAM_MAX,
    amplitude = max - min,
    nazwa_2 = "Nowowiejska",
    day_period = case_when(
      pora.dnia == "szczyt poranny [7:00 - 9:59]"  ~ "szczyt poranny\n[7:00 - 9:59]",
      pora.dnia == "szczyt popołudniowy [15:00 - 17:59]" ~ paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]")
    ),
    day_period_2 = factor(day_period, levels = c("szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"))),
    day_period = factor(day_period, levels = c("szczyt poranny\n[7:00 - 9:59]", "reszta dzien", paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"), "noc")),
    
    ) 


n_set <- 29

row.names(kz) <- NULL
kz_rep <- kz[rep(row.names(kz), each = n_set), ] 
kz_rep$bin_min <- c(0:(n_set - 1)) / n_set
kz_rep$bin_max <- c(1:n_set) / n_set
kz_rep$a <- c(1:ceiling(n_set / 2), (ceiling(n_set / 2) - 1):1) / ceiling(n_set / 2)
kz_rep <- kz_rep %>%
  mutate(min2 = min +  bin_min * amplitude,
         max2 = min +  bin_max * amplitude,
  )


auta <- auta %>%
      mutate(
        x = 1,
        date = as.Date(paste0(rok, "-", miesiac, "-", dzien)),
        week_day_text = weekdays(date),
        weekday_type = ifelse(week_day_text  %in% c('Satarday', 'Sunday'), "weekend", "weekday") ,
        
        day_period = case_when(
          #godzina  %in% c(19, 20, 21, 22, 23, 2, 0, 1, 2, 3, 4, 5, 6) ~ "noc",
          godzina  %in% c(7, 8, 9) ~ "szczyt poranny\n[7:00 - 9:59]",
          godzina  %in% c(15, 16, 17) ~ paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"),
          godzina  %in% c(10, 11, 12, 13, 14, 18) ~ "reszta dnia",
          T ~ "reszta dnia"),
        day_period_2 = factor(day_period, levels = c("szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"))),
        day_period = factor(day_period, levels = c("szczyt poranny\n[7:00 - 9:59]", "reszta dnia", paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"), "noc")),
        
        nazwa_2 = "Nowowiejska"
      )



t <- auta %>%
  filter(day_period != "reszta dnia") %>%
  group_by(x,  nazwa, date, weekday_type, day_period) %>%
  summarise(liczba_pojazdow = sum(liczba_pojazdow)) %>%
  group_by(x, nazwa, weekday_type, day_period) %>%
  summarise(
    mediana = median(liczba_pojazdow),
    avg = mean(liczba_pojazdow),
    ) 
  
auta_agg <- auta %>% 
  filter(
    !dzien %in% c(1, 6),
    weekday_type == "weekday",
    day_period %in% c("szczyt poranny\n[7:00 - 9:59]", paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"))
  ) %>%
  group_by(x, nazwa, nazwa_2, date, weekday_type, day_period_2) %>%
  summarise(liczba_pojazdow = sum(liczba_pojazdow)) %>%
  
  merge(kz %>% select(day_period_2, Liczba), by = c("day_period_2")) %>%
  mutate(
    liczba_aut = liczba_pojazdow, # - Liczba, gdyby były autobusy
    min = liczba_aut * CAR_MIN,
    max = liczba_aut * CAR_MAX,
    category = "Transport indywidualny (auta)"
    ) 



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### eda ####


w <- ggplot() +
  geom_segment(data = auta_agg, 
               aes(x = x - 0.05, color = category, y = min, yend = max),
               linewidth = 10, lineend = "butt", alpha = 0.1) + 
  geom_segment(data = kz_rep, 
               aes(x = x + 0.05, color = category, y = min2, yend = max2, alpha = a),
               linewidth = 10, lineend = "butt") + 
  facet_wrap(day_period ~x) +
  coord_cartesian(y = c(0, 5 * 1000)) +
  scale_x_continuous(
    breaks = c(),
    labels = c(
      "Nowowiejska - Jedności Narodowej")
  ) + 
  labs(
    #title = paste0("Na trasach, po których porusza si", ę, " wi", ę, "cej mieszka", ń, "c", ó, "w autobusami niż autami, powinny zostać wydzielone buspasy"),
    title = "xxxxxx",
    subtitle = "XXXXX",
    y = paste0("Liczba pasa", ż, "er", ó, "w [3 godziny]"),
    x = paste0("Skrzy", ż, "owanie"), 
    color = "",
    caption = paste0(
      "Autor: WroData (Krzysztof Karabon) | Dane: MPK Wroc", ł, "aw; ITS (ZDIUM) | Czerwiec 2025, dni robocze",
      "\n",    
      "Za", ł, "o", ż, "enia: liczba pasażerów w aucie ", CAR_MIN, "-", CAR_MAX,", w tramwaju ", TRAM_MIN, "-", TRAM_MAX, ", ",
      "linie - ", 
      "Nowowiejska - Jedności Narodowej: 1, 19, 76")) +
  scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
  THEME +
  scale_color_manual(
    values = c("Komunikacja zbiorowa (tramwaje)" = C1, "Transport indywidualny (auta)" = C2),
    labels = c("Komunikacja zbiorowa (tramwaje)", "Transport indywidualny (auta)")
  ) + 
  guides(
    alpha = FALSE,
    colour = guide_legend(override.aes = list(alpha = 1))
    )

plot(w)



# save
png(filename = paste0(OUT_PATH, "", "Wszystkie KZ vs TI - ",  Sys.Date(), " .png", sep=""),
    bg = FILL_COL, width = 10, height = 7, units = 'in', res = 500
)
plot(w)
dev.off()



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### eda - do miasta, szczyt poranny ####

w <- ggplot() +
  geom_segment(data = auta_agg %>% 
                 filter(kierunek == "do miasta", day_period == "szczyt poranny\n[7:00 - 9:59]")
               , 
               aes(x = x - 0.1, color = category, y = min, yend = max),
               linewidth = 10, lineend = "butt", alpha = 0.1) + 
  geom_segment(data = kz_rep %>% 
                 filter(kierunek == "do miasta", day_period == "szczyt poranny\n[7:00 - 9:59]")
               ,
               aes(x = x + 0.1, color = category, y = min2, yend = max2, alpha = a),
               linewidth = 10, lineend = "butt") + 
  coord_cartesian(y = c(0, 10 * 1000)) +
  scale_x_continuous(
    breaks = c(1, 2, 3, 4),
    labels = c(
      "Armii Krajowej\nBorowska", 
      "Most Szczytnicki\nKochanowskiego", 
      "Wyszynskiego\nSienkiewicza",
      "Traugutta\nPodwale")
  ) + 
  labs(
    #title = paste0("Na trasach, po których porusza si", ę, " wi", ę, "cej mieszka", ń, "c", ó, "w autobusami niż autami, powinny zostać wydzielone buspasy"),
    title = paste0("Trasy o wi", ę, "kszym ruchu pasa", ż, "er", ó, "w korzystaj", ą, "cych z autobus", ó, "w ni", ż, " z aut powinny mie", ć, " buspasy"),
    subtitle = paste0(
      "Wybrane skrzy", ż, "owania jako przyk", ł,"ad dla wycinku d", ł, "u", ż, "szych tras wymagających wydzielenia",
      "\n",
      'Kierunek "do centrum", szczyt poranny [7:00 - 9:59]'
    ),    
    y = paste0("Liczba pasa", ż, "er", ó, "w [3 godziny]"),
    x = paste0("Skrzy", ż, "owanie"), 
    color = "",
    caption = paste0(
      "Autor: WroData | Dane: MPK Wroc", ł, "aw; ITS (ZDIUM) | Stycze", ń, " 2024 dni robocze",
      "\n",    
      "Za", ł, "o", ż, "enia: liczba pasa", ż, "er", ó, "w w aucie ", CAR_MIN, "-", CAR_MAX,", w autobusie ", BUS_MIN, "-", BUS_MAX, ", ",
      "linie - ", 
      "Armii Krajowej - Borowska: K, 112, 113, 145, 146 | ", 
      "Most Szczytnicki - Kochanowskiego:", 
      "\n", 
      "D, 116, 121, 131, 151, 911, 921 | ",
      "Wyszynskiego - Sienkiewicza: A, N, 904, 914, 924 | ",
      "Traugutta - Podwale: D, N, (potencjalnie 145, 146, 149)")
  ) +
  scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
  THEME +
  scale_color_manual(
    values = c("Komunikacja zbiorowa (autobusy)" = C1, "Transport indywidualny (auta)" = C2),
    labels = c("Komunikacja zbiorowa (autobusy)", "Transport indywidualny (auta)")
  ) + 
  guides(
    alpha = FALSE,
    colour = guide_legend(override.aes = list(alpha = 1))
  )





# save
png(filename = paste0(OUT_PATH, "", "do miasta, szczyt poranny KZ vs TI - ",  Sys.Date(), " .png", sep=""),
    bg = FILL_COL, width = 10, height = 7, units = 'in', res = 500
)
plot(w)
dev.off()



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
#### eda - do miasta, szczyt poranny ####
w <- ggplot() +
  geom_segment(data = auta_agg %>% 
                 filter(kierunek == "z miasta", day_period == paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"))
               , 
               aes(x = x - 0.1, color = category, y = min, yend = max),
               linewidth = 10, lineend = "butt", alpha = 0.1) + 
  geom_segment(data = kz_rep %>% 
                 filter(kierunek == "z miasta", day_period == paste0("szczyt popo", ł, "udniowy\n[15:00 - 17:59]"))
               ,
               aes(x = x + 0.1, color = category, y = min2, yend = max2, alpha = a),
               linewidth = 10, lineend = "butt") + 
  coord_cartesian(y = c(0, 10 * 1000)) +
  scale_x_continuous(
    breaks = c(1, 2, 3, 4),
    labels = c(
      "Armii Krajowej\nBorowska", 
      "Most Szczytnicki\nKochanowskiego", 
      "Wyszynskiego\nSienkiewicza",
      "Traugutta\nPodwale")
  ) + 
  labs(
    #title = paste0("Na trasach, po których porusza si", ę, " wi", ę, "cej mieszka", ń, "c", ó, "w autobusami niż autami, powinny zostać wydzielone buspasy"),
    title = paste0("Trasy o wi", ę, "kszym ruchu pasa", ż, "er", ó, "w korzystaj", ą, "cych z autobus", ó, "w ni", ż, " z aut powinny mie", ć, " buspasy"),
    subtitle = paste0(
      "Wybrane skrzy", ż, "owania jako przyk", ł,"ad dla wycinku d", ł, "u", ż, "szych tras wymagających wydzielenia",
      "\n",
      'Kierunek "z centrum", szczyt popo', ł, "udniowy [15:00 - 17:59]"
      ),
    y = paste0("Liczba pasa", ż, "er", ó, "w [3 godziny]"),
    x = paste0("Skrzy", ż, "owanie"), 
    color = "",
    caption = paste0(
      "Autor: WroData | Dane: MPK Wroc", ł, "aw; ITS (ZDIUM) | Stycze", ń, " 2024 dni robocze",
      "\n",    
      "Za", ł, "o", ż, "enia: liczba pasa", ż, "er", ó, "w w aucie ", CAR_MIN, "-", CAR_MAX,", w autobusie ", BUS_MIN, "-", BUS_MAX, ", ",
      "linie - ", 
      "Armii Krajowej - Borowska: K, 112, 113, 145, 146 | ", 
      "Most Szczytnicki - Kochanowskiego:", 
      "\n", 
      "D, 116, 121, 131, 151, 911, 921 | ",
      "Wyszynskiego - Sienkiewicza: A, N, 904, 914, 924 | ",
      "Traugutta - Podwale: D, N, (potencjalnie 145, 146, 149)")
  ) + 
  scale_y_continuous(labels = function(x) format(x, big.mark = " ", scientific = FALSE)) +
  THEME +
  scale_color_manual(
    values = c("Komunikacja zbiorowa (autobusy)" = C1, "Transport indywidualny (auta)" = C2),
    labels = c("Komunikacja zbiorowa (autobusy)", "Transport indywidualny (auta)")
  ) + 
  guides(
    alpha = FALSE,
    colour = guide_legend(override.aes = list(alpha = 1))
  )





# save
png(filename = paste0(OUT_PATH, "", "z miasta, szczyt popołudniowy KZ vs TI - ",  Sys.Date(), " .png", sep=""),
    bg = FILL_COL, width = 10, height = 7, units = 'in', res = 500
)
plot(w)
dev.off()

