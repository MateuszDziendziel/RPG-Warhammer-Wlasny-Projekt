###### OBLICZENIA POD GRĘ CZARODZIEJEM W WARHAMMERZE ######

#========================================================#
#                     PODSTAWY                           #
#========================================================#

# Rzucamy kośćmi:
# - k10  (1, 2, ..., 10)
# - k100 (1, 2, ..., 100)

# POZIOM MOCY - suma wyników na wyrzuconych kościach
# Przykład:
# pierwsza kość:3
# druga kość  : 7
# trzecia     : 10
# suma        : 3 + 7 + 10 = 20
# => Osiągnięty poziom mocy = 20


#========================================================#
#                 WARIANTY RZUTÓW                       #
#========================================================#

# 1) Standardowy rzut
#    -> Rzucamy n kośćmi k10 i sumujemy wynik

# 2) Mroczna kostka
#    -> Rzucamy (n + 1) kośćmi k10
#    -> Odrzucamy najniższy wynik
#    -> Sumujemy pozostałe kości

# 3) Zaklęcie czarnoksięskie
#    -> Rzucamy n kośćmi k10 i sumujemy wynik
#    -> Dorzucamy 1 kość k10, która liczy się tylko do manifestacji

# 4) Ryzyko
#    -> Jednoczesne wystąpienie:
#       - mrocznej kostki
#       - zaklęcia czarnoksięskiego


#========================================================#
#              MANIFESTACJA CHAOSU                      #
#========================================================#

# a) Pomniejsza manifestacja chaosu
#    -> Wyrzucenie 2 takich samych liczb podczas rzutu na moc

# b) Poważna manifestacja chaosu
#    -> Wyrzucenie 3 takich samych liczb ...

# c) Katastrofalna manifestacja chaosu
#    -> Wyrzucenie 4 takich samych liczb ...


#========================================================#
#                    UWAGI                              #
#========================================================#

# UWAGA 1:
# Pomniejsza manifestacja:
#   - wynik 91–00 -> przejście do poważnej manifestacji
#
# Poważna manifestacja:
#   - wynik 91–00 -> przejście do katastrofalnej
#
# Katastrofalna manifestacja:
#   - wynik 81–00 -> śmierć postaci

# UWAGA 2:
# - Może wystąpić kilka manifestacji na jeden rzut
# - Przy wyrzuceniu na np. 6 kostkach 6 takich samych liczb
# najpierw wykorzytsujemy 4 na katastrofalną, następnie 2 pozostałe
# na pomniejszą. Czyli najpierw najgorsza możliwa manifestacja, potem reszta
#  - Przy występieniu manifestacji od razu rzucamy k100 aby zdeterminować jej efekt
# 
# 


#========================================================#
#                 CEL PROJEKTU                          #
#========================================================#

# 1) Oszacować prawdopodobieństwo uzyskania
#    każdego poziomu mocy z przedziału 1:31
#    przy rzucie n kośćmi k10

# 2) Wyliczyć:
#    - prawdopodobieństwo każdego rodzaju manifestacji
#    - całkowity % na jakąkolwiek manifestację
#    - szansę na śmierć postaci

#========================================================#
#               WCZYTANIE PAKIETÓW                      #
#========================================================#

library(dplyr)
library(ggplot2)
library(clipr)
library(tidyr)


#========================================================#
#              STANDARD DICE – ZAŁOŻENIA                #
#========================================================#

# Celem tej sekcji jest:
# - wygenerowanie rozkładu prawdopodobieństwa sumy rzutów k10
# - dla od 2 do 8 kości
# - oraz obliczenie szansy osiągnięcia danego Poziomu Mocy (1–31)


#========================================================#
#           INICJALIZACJA STRUKTURY WYNIKÓW             #
#========================================================#

PowerLevel_StandardDice <- matrix(NA, nrow = 7, ncol = 31)

rownames(PowerLevel_StandardDice) <- paste0(2:8, " dices")
colnames(PowerLevel_StandardDice) <- paste0("PM ", 1:31)

PowerLevel_StandardDice.df <- as.data.frame(PowerLevel_StandardDice)


#========================================================#
#        PRZYGOTOWANIE ROZKŁADU DLA 1 KOŚCI             #
#========================================================#

dice_1 <- data.frame(
  dice_1.possibilities = 1:10,
  dice_1.probabilities = rep(0.1, 10)
)

current_distribution <- dice_1
final_distribution   <- data.frame()

n <- 8


#========================================================#
#     GENEROWANIE ROZKŁADÓW DLA KOLEJNYCH KOŚCI         #
#========================================================#

# Mechanizm:
# - łączymy aktualny rozkład z kolejną kością
# - liczymy nowe sumy i prawdopodobieństwa
# - agregujemy wyniki

for (i in 2:n) {
  
  all_combinations <- cross_join(current_distribution, dice_1)
  
  calculated_outcomes <- all_combinations %>%
    mutate(
      new_possibilities  = .[[1]] + .[[3]],
      new_probabilities  = .[[2]] * .[[4]]
    )
  
  aggregated_distribution <- calculated_outcomes %>%
    group_by(new_possibilities) %>%
    summarize(final_probability = sum(new_probabilities), .groups = "drop")
  
  current_distribution <- aggregated_distribution
  
  current_result <- aggregated_distribution %>%
    mutate(dice_number = i)
  
  final_distribution <- bind_rows(final_distribution, current_result)
}


#========================================================#
#        PORZĄDKOWANIE FINALNEGO ROZKŁADU               #
#========================================================#

final_distribution <- final_distribution %>%
  rename(
    possible_outcome             = new_possibilities,
    probability_of_given_outcome = final_probability,
    number_of_dices              = dice_number
  ) %>%
  relocate(number_of_dices)


#========================================================#
#     OBLICZANIE PRAWDOPODOBIEŃSTW POZIOMU MOCY         #
#========================================================#

# Dla każdej liczby kości:
# liczymy szansę uzyskania wyniku >= danego poziomu mocy

for (dice in 2:n) {
  for (PowerLevel in 1:31) {
    
    filtered_probability <- final_distribution %>%
      filter(
        number_of_dices == dice,
        possible_outcome >= PowerLevel
      ) %>%
      pull(probability_of_given_outcome)
    
    summed_probability <- sum(filtered_probability)
    
    column <- paste0("PM ", PowerLevel)
    row    <- dice - 1
    
    PowerLevel_StandardDice.df[row, column] <- summed_probability
  }
}


#========================================================#
#        FORMATOWANIE TABELI WYNIKOWEJ                  #
#========================================================#

# Zamiana na procenty i zaokrąglenie
PowerLevel_StandardDice.df <- round(PowerLevel_StandardDice.df * 100, 1)


# Dodanie wiersza dla 1 kości (ręcznie)
dice_1_chances <- c(seq(100, 10, by = -10), rep(0, 21))

row_1 <- as.data.frame(matrix(dice_1_chances, nrow = 1))
colnames(row_1) <- colnames(PowerLevel_StandardDice.df)
rownames(row_1) <- "1 dice"

PowerLevel_StandardDice.df <- rbind(row_1, PowerLevel_StandardDice.df)


#========================================================#
#                   PODGLĄD WYNIKÓW                     #
#========================================================#

View(PowerLevel_StandardDice.df)
#========================================================#
#                 DARK DICE – ZAŁOŻENIA                 #
#========================================================#

# Cel:
# Obliczenie dokładnego rozkładu prawdopodobieństwa dla mechaniki:
# "Mroczna Kostka"
# (rzut n+1 kośćmi d10, odrzucenie najniższego wyniku, suma reszty)

# Metoda:
# Iteracyjna agregacja przestrzeni stanów (bez symulacji Monte Carlo)

# Problem:
# Eksplozja kombinatoryczna (np. 10^8 kombinacji dla 8 kości)

# Rozwiązanie:
# Kompresja stanów:
# - przechowujemy tylko (suma, minimum, prawdopodobieństwo)
# - agregujemy identyczne stany w locie


#========================================================#
#        INICJALIZACJA STRUKTURY WYNIKÓW                #
#========================================================#

PowerLevel_DarkDice <- matrix(0, nrow = 8, ncol = 31)

rownames(PowerLevel_DarkDice) <- paste0(1:8, " dices (Base)")
colnames(PowerLevel_DarkDice) <- paste0("PM ", 1:31)

PowerLevel_DarkDice.df <- as.data.frame(PowerLevel_DarkDice)


#========================================================#
#           DEFINICJA POJEDYNCZEJ KOŚCI (k10)           #
#========================================================#

dice_1 <- data.frame(
  roll_possibility_for_1_dice = 1:10,
  roll_probability_for_1_dice = rep(0.1, 10)
)


#========================================================#
#        PĘTLA GŁÓWNA – LICZBA KOŚCI BAZOWYCH           #
#========================================================#

# Każdy przebieg to niezależny scenariusz (reset stanu)

for (base_dice in 1:8) {
  
  dark_dice_throw <- base_dice + 1
  
  # Stan początkowy: jedna kość
  current_dark_dist <- data.frame(
    current_sum  = 1:10,
    current_min  = 1:10,
    current_prob = rep(0.1, 10)
  )
  
  
  #====================================================#
  #       PĘTLA WEWNĘTRZNA – DODAWANIE KOŚCI           #
  #====================================================#
  
  if (dark_dice_throw >= 2) {
    
    for (i in 2:dark_dice_throw) {
      
      all_combinations <- cross_join(current_dark_dist, dice_1)
      
      calculated_outcomes <- all_combinations %>%
        mutate(
          new_sum  = current_sum + roll_possibility_for_1_dice,
          new_min  = pmin(current_min, roll_possibility_for_1_dice),
          new_prob = current_prob * roll_probability_for_1_dice
        )
      
      aggregated_distribution <- calculated_outcomes %>%
        group_by(new_sum, new_min) %>%
        summarize(final_prob = sum(new_prob), .groups = "drop")
      
      current_dark_dist <- aggregated_distribution %>%
        rename(
          current_sum  = new_sum,
          current_min  = new_min,
          current_prob = final_prob
        )
    }
  }
  
  
  #====================================================#
  #           FINALNY KROK – USUNIĘCIE MINIMUM         #
  #====================================================#
  
  final_dark_dice_power_levels <- current_dark_dist %>%
    mutate(final_power_level = current_sum - current_min) %>%
    group_by(final_power_level) %>%
    summarize(total_probability = sum(current_prob), .groups = "drop")
  
  
  #====================================================#
  #     OBLICZENIE SZANS NA POZIOM MOCY (>= PM)        #
  #====================================================#
  
  for (PowerLevel in 1:31) {
    
    filtered_data <- final_dark_dice_power_levels %>%
      filter(final_power_level >= PowerLevel)
    
    summed_probability <- sum(filtered_data$total_probability)
    
    column <- paste0("PM ", PowerLevel)
    row    <- base_dice
    
    PowerLevel_DarkDice.df[row, column] <- summed_probability
  }
}


#========================================================#
#            FORMATOWANIE TABELI WYNIKOWEJ              #
#========================================================#

PowerLevel_DarkDice.df <- round(PowerLevel_DarkDice.df * 100, 1)


#========================================================#
#                   PODGLĄD WYNIKÓW                     #
#========================================================#

View(PowerLevel_DarkDice.df)

#========================================================#
#         SYMULACJA MONTE CARLO (WALIDACJA)              #
#========================================================#

# Cel:
# Niezależne sprawdzenie poprawności modelu dokładnego
# (porównanie wyników z symulacją losową)

# Przypadek testowy:
# n = 2 bazowe kości → rzucamy 3 kośćmi (Mroczna Kostka)

n_symulacji <- 1e6  # 1 000 000 powtórzeń

#========================================================#
#                GENEROWANIE SYMULACJI                  #
#========================================================#

wyniki_monte_carlo <- replicate(n_symulacji, {
  
  rzuty <- sample(1:10, 3, replace = TRUE)  # Rzut 3k10
  sum(rzuty) - min(rzuty)                   # Mechanika Dark Dice
  
})


#========================================================#
#            ROZKŁAD EMPIRYCZNY (%)                     #
#========================================================#

rozkład_empiryczny <- prop.table(table(wyniki_monte_carlo)) * 100
round(rozkład_empiryczny, 2)


#========================================================#
#        ROZKŁAD SKUMULOWANY (>= PM)                    #
#========================================================#

skumulowany_empiryczny <- rev(cumsum(rev(rozkład_empiryczny)))
round(skumulowany_empiryczny, 2)
#========================================================#
#              MANIFESTACJE CHAOSU                      #
#========================================================#

# Cel:
# - Oszacowanie liczby manifestacji (pomniejsze, poważne, katastrofalne)
# - Uwzględnienie kaskady rzutów k100
# - Wyliczenie wartości oczekiwanej śmierci postaci

# Metoda:
# Monte Carlo + własności wartości oczekiwanej


#========================================================#
#              PARAMETRY SYMULACJI                      #
#========================================================#

n_max <- 10
n_simulations <- 1e6  # 1 000 000 powtórzeń

wyniki_lista <- list()

cat("Rozpoczynam symulację Monte Carlo...\n")


#========================================================#
#     KROK 1: SYMULACJA BAZOWYCH MANIFESTACJI (k10)     #
#========================================================#

for (i in 2:n_max) {
  
  symulacja <- replicate(n_simulations, {
    
    rzut <- sample(1:10, i, replace = TRUE)
    
    # Zliczenie wystąpień każdej wartości (1–10)
    zliczenia <- tabulate(rzut, nbins = 10)
    
    #--- Krok A: Katastrofalne (pakiety po 4) ---#
    katastrofalne <- sum(zliczenia %/% 4)
    
    #--- Krok B: Reszty po odjęciu czwórek ---#
    reszty <- zliczenia %% 4
    
    #--- Krok C: Poważne i Pomniejsze ---#
    powazne   <- sum(reszty == 3)
    pomniejsze <- sum(reszty == 2)
    
    # Wynik pojedynczego rzutu
    c(
      pomniejsza   = pomniejsze,
      powazna      = powazne,
      katastrofalna = katastrofalne
    )
  })
  
  
  #====================================================#
  #        WARTOŚCI OCZEKIWANE (ŚREDNIA)              #
  #====================================================#
  
  wartosci_oczekiwane <- rowMeans(symulacja)
  
  wyniki_lista[[i]] <- data.frame(
    liczba_kosci         = i,
    baza_pomniejsze      = wartosci_oczekiwane["pomniejsza"],
    baza_powazne         = wartosci_oczekiwane["powazna"],
    baza_katastrofalne   = wartosci_oczekiwane["katastrofalna"]
  )
}


#========================================================#
#          SCALENIE WYNIKÓW DO RAMKI DANYCH             #
#========================================================#

Baza_Manifestacji.df <- bind_rows(wyniki_lista)


#========================================================#
#   KROK 2: KASKADY k100 + WARTOŚĆ OCZEKIWANA ŚMIERCI   #
#========================================================#

# Mechanika:
# - 10% przejście w górę (pomniejsza → poważna → katastrofalna)
# - 20% śmierć na poziomie katastrofalnym

Wyniki_Koncowe.df <- Baza_Manifestacji.df %>%
  mutate(
    
    #--- Liczba rzutów na poziomach (z kaskadą) ---#
    E_rzuty_Pomniejsza     = baza_pomniejsze,
    E_rzuty_Powazna        = baza_powazne + (0.10 * E_rzuty_Pomniejsza),
    E_rzuty_Katastrofalna  = baza_katastrofalne + (0.10 * E_rzuty_Powazna),
    
    #--- Finalne efekty (bez przejścia wyżej) ---#
    E_final_Pomniejsza     = E_rzuty_Pomniejsza * 0.90,
    E_final_Powazna        = E_rzuty_Powazna * 0.90,
    E_final_Katastrofalna  = E_rzuty_Katastrofalna * 0.80,
    
    #--- Śmierć ---#
    E_Smierc               = E_rzuty_Katastrofalna * 0.20
  ) %>%
  select(
    liczba_kosci,
    E_final_Pomniejsza,
    E_final_Powazna,
    E_final_Katastrofalna,
    E_Smierc
  ) %>%
  mutate(across(-liczba_kosci, ~ round(., 4)))


#========================================================#
#                   PODGLĄD WYNIKÓW                     #
#========================================================#

cat("Obliczenia zakończone.\n")
View(Wyniki_Koncowe.df)