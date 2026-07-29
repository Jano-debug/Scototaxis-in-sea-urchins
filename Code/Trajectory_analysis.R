

library(tidyverse)
library(grid)
library(ggrepel)




####################### Vektor Diagramm ########################################

# Vektorfunktion für Setup 1 + 2 (mit schwarzem Punkt als Ziel)

berechne_vektor <- function(df) {
  target <- df %>% filter(object_id == 2) %>% slice(1)
  if (nrow(target) == 0) {
    target_x <- NA; target_y <- NA
  } else {
    target_x <- target$x; target_y <- target$y
  }
  
  urchin <- df %>% filter(object_id == 1) %>% arrange(timestamp_ms)
  x_start <- first(urchin$x); y_start <- first(urchin$y)
  x_end   <- last(urchin$x);  y_end   <- last(urchin$y)
  
  dx <- x_end - x_start; dy <- y_end - y_start
  move_angle  <- atan2(dy, dx) * 180 / pi
  move_length <- sqrt(dx^2 + dy^2)
  
  if (!is.na(target_x)) {
    target_angle <- atan2(target_y - y_start, target_x - x_start) * 180 / pi
    angle_rel <- ((move_angle - target_angle + 180) %% 360) - 180
  } else {
    target_angle <- NA; angle_rel <- NA
  }
  
  total_path_length <- urchin %>%
    mutate(step_length = sqrt((x - lag(x))^2 + (y - lag(y))^2)) %>%
    summarise(total = sum(step_length, na.rm = TRUE)) %>% pull(total)
  efficacy <- ifelse(total_path_length > 0, move_length / total_path_length, NA)
  
  tibble(x_start, y_start, x_end, y_end,
         target_x, target_y,
         move_angle, target_angle, angle_rel,
         move_length, total_path_length, efficacy)
}



# Vektorfunktion für Kontrolle (mit 2 Eckpunkten)
# object_id 1 = Seeigel, 2 = Ecke A, 3 = Ecke B

berechne_vektor_control <- function(df) {
  ref_A <- df %>% filter(object_id == 2) %>% slice(1)
  ref_B <- df %>% filter(object_id == 3) %>% slice(1)
  
  if (nrow(ref_A) == 0 | nrow(ref_B) == 0) {
    ref_angle <- NA
  } else {
    ref_angle <- atan2(ref_B$y - ref_A$y, ref_B$x - ref_A$x) * 180 / pi
  }
  
  urchin <- df %>% filter(object_id == 1) %>% arrange(timestamp_ms)
  x_start <- first(urchin$x); y_start <- first(urchin$y)
  x_end   <- last(urchin$x);  y_end   <- last(urchin$y)
  
  dx <- x_end - x_start; dy <- y_end - y_start
  move_angle_raw <- atan2(dy, dx) * 180 / pi
  move_length <- sqrt(dx^2 + dy^2)
  
  if (!is.na(ref_angle)) {
    move_angle <- ((move_angle_raw - ref_angle + 180) %% 360) - 180
  } else {
    move_angle <- NA
  }
  
  total_path_length <- urchin %>%
    mutate(step_length = sqrt((x - lag(x))^2 + (y - lag(y))^2)) %>%
    summarise(total = sum(step_length, na.rm = TRUE)) %>% pull(total)
  efficacy <- ifelse(total_path_length > 0, move_length / total_path_length, NA)
  
  tibble(x_start, y_start, x_end, y_end,
         ref_angle, move_angle_raw, move_angle,
         move_length, total_path_length, efficacy)
}




# Ordner einlesen und Datentypen korrigieren

lese_ordner <- function(ordner) {
  files <- list.files(ordner, pattern = "\\.csv$", full.names = TRUE)
  files %>%
    map_df(~ read_delim(.x, delim = ";",
                        locale = locale(decimal_mark = "."),
                        show_col_types = FALSE) %>%
             mutate(trial_id = tools::file_path_sans_ext(basename(.x)))) %>%
    mutate(
      timestamp_ms = as.numeric(timestamp_ms),
      object_id    = as.numeric(object_id),
      x            = as.numeric(x),
      y            = as.numeric(y)
    )
}





# Daten einlesen und Vektoren berechnen

data_A.lixula_setup1  <- lese_ordner("/Users/janelemmen/Desktop/MASTER/Going wild/Corsica/scototaxis/csv/setup1/black")
data_A.lixula_setup2  <- lese_ordner("/Users/janelemmen/Desktop/MASTER/Going wild/Corsica/scototaxis/csv/setup2/black")
data_P.lividus_setup1 <- lese_ordner("/Users/janelemmen/Desktop/MASTER/Going wild/Corsica/scototaxis/csv/setup1/orange")
data_P.lividus_setup2 <- lese_ordner("/Users/janelemmen/Desktop/MASTER/Going wild/Corsica/scototaxis/csv/setup2/orange")
data_control_A.lixula  <- lese_ordner("/Users/janelemmen/Desktop/MASTER/Going wild/Corsica/scototaxis/csv/control/black")
data_control_P.lividus <- lese_ordner("/Users/janelemmen/Desktop/MASTER/Going wild/Corsica/scototaxis/csv/control/orange")

vektoren_A.lixula_setup1  <- data_A.lixula_setup1  %>% group_by(trial_id) %>%
  group_modify(~ berechne_vektor(.x)) %>% ungroup()
vektoren_A.lixula_setup2  <- data_A.lixula_setup2  %>% group_by(trial_id) %>%
  group_modify(~ berechne_vektor(.x)) %>% ungroup()
vektoren_P.lividus_setup1 <- data_P.lividus_setup1 %>% group_by(trial_id) %>%
  group_modify(~ berechne_vektor(.x)) %>% ungroup()
vektoren_P.lividus_setup2 <- data_P.lividus_setup2 %>% group_by(trial_id) %>%
  group_modify(~ berechne_vektor(.x)) %>% ungroup()
vektoren_control_A.lixula  <- data_control_A.lixula  %>% group_by(trial_id) %>%
  group_modify(~ berechne_vektor_control(.x)) %>% ungroup()
vektoren_control_P.lividus <- data_control_P.lividus %>% group_by(trial_id) %>%
  group_modify(~ berechne_vektor_control(.x)) %>% ungroup()







# Einzelplots (Vektor-Diagramme pro Gruppe)

max_len <- 1
theta_c <- seq(0, 2*pi, length.out = 500)
circle  <- data.frame(x = max_len * cos(theta_c), y = max_len * sin(theta_c))

plot_vektor_setup <- function(vektor_daten, titel) {
  plot_dat <- vektor_daten %>%
    filter(!is.na(angle_rel)) %>%
    mutate(angle_rad = angle_rel * pi / 180,
           xend = efficacy * cos(angle_rad),
           yend = efficacy * sin(angle_rad))
  
  ggplot() +
    geom_path(data = circle, aes(x, y), linewidth = 0.4, color = "grey60") +
    geom_segment(aes(x = 0, y = 0, xend = cos( 45*pi/180), yend = sin( 45*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    geom_segment(aes(x = 0, y = 0, xend = cos(-45*pi/180), yend = sin(-45*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    geom_segment(aes(x = 0, y = 0, xend = cos(135*pi/180), yend = sin(135*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    geom_segment(aes(x = 0, y = 0, xend = cos(-135*pi/180), yend = sin(-135*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    annotate("text", x =  1.1, y = 0.2, label = "1", size = 4, color = "grey40") +
    annotate("text", x = -1.1, y = 0,   label = "2", size = 4, color = "grey40") +
    annotate("text", x =  0,   y = 1.1, label = "3", size = 4, color = "grey40") +
    annotate("text", x =  0,   y = -1.1, label = "4", size = 4, color = "grey40") +
    geom_point(aes(x = max_len, y = 0), size = 4, color = "black") +
    annotate("text", x = max_len * 1.08, y = 0, label = "dot", hjust = 0) +
    geom_segment(data = plot_dat,
                 aes(x = 0, y = 0, xend = xend, yend = yend),
                 arrow = arrow(length = unit(0.25, "cm")),
                 linewidth = 1, color = "red") +
    geom_text_repel(data = plot_dat,
                    aes(x = xend, y = yend, label = str_extract(trial_id, "\\d+")),
                    size = 3, color = "black") +
    geom_point(aes(x = 0, y = 0), size = 2) +
    coord_equal() +
    theme_void() +
    ggtitle(titel)
}

plot_vektor_control <- function(vektor_daten, titel) {
  plot_dat <- vektor_daten %>%
    filter(!is.na(move_angle)) %>%
    mutate(angle_rad = move_angle * pi / 180,
           xend = efficacy * cos(angle_rad),
           yend = efficacy * sin(angle_rad))
  
  ggplot() +
    geom_path(data = circle, aes(x, y), linewidth = 0.4, color = "grey60") +
    geom_segment(aes(x = 0, y = 0, xend = cos( 45*pi/180), yend = sin( 45*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    geom_segment(aes(x = 0, y = 0, xend = cos(-45*pi/180), yend = sin(-45*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    geom_segment(aes(x = 0, y = 0, xend = cos(135*pi/180), yend = sin(135*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    geom_segment(aes(x = 0, y = 0, xend = cos(-135*pi/180), yend = sin(-135*pi/180)),
                 linetype = "dashed", color = "grey40", linewidth = 0.5) +
    annotate("text", x =  1.1, y = 0.2, label = "1", size = 4, color = "grey40") +
    annotate("text", x = -1.1, y = 0,   label = "2", size = 4, color = "grey40") +
    annotate("text", x =  0,   y = 1.1, label = "3", size = 4, color = "grey40") +
    annotate("text", x =  0,   y = -1.1, label = "4", size = 4, color = "grey40") +
    geom_segment(data = plot_dat,
                 aes(x = 0, y = 0, xend = xend, yend = yend),
                 arrow = arrow(length = unit(0.25, "cm")),
                 linewidth = 1, color = "red") +
    geom_text_repel(data = plot_dat,
                    aes(x = xend, y = yend, label = str_extract(trial_id, "\\d+")),
                    size = 3, color = "black") +
    geom_point(aes(x = 0, y = 0), size = 2) +
    coord_equal() +
    theme_void() +
    ggtitle(titel)
}

print(plot_vektor_setup(vektoren_A.lixula_setup1,
                        "Directionality A.lixula setup 1"))
print(plot_vektor_setup(vektoren_A.lixula_setup2,
                        "Directionality A.lixula setup 2"))
print(plot_vektor_setup(vektoren_P.lividus_setup1,
                        "Directionality P.lividus setup 1"))
print(plot_vektor_setup(vektoren_P.lividus_setup2,
                        "Directionality P.lividus setup 2"))
print(plot_vektor_control(vektoren_control_A.lixula,
                          "Directionality A.lixula control"))
print(plot_vektor_control(vektoren_control_P.lividus,
                          "Directionality P.lividus control"))







# Kombinierte Datensätze + Sektor-Klassifizierung


# Setup 1 + 2 zusammenführen
vektoren_combined <- bind_rows(
  vektoren_A.lixula_setup1  %>% mutate(species = "A.lixula",  setup = "setup1"),
  vektoren_A.lixula_setup2  %>% mutate(species = "A.lixula",  setup = "setup2"),
  vektoren_P.lividus_setup1 %>% mutate(species = "P.lividus", setup = "setup1"),
  vektoren_P.lividus_setup2 %>% mutate(species = "P.lividus", setup = "setup2")
) %>%
  filter(!is.na(angle_rel)) %>%
  mutate(
    sektor = case_when(
      angle_rel >= -45  & angle_rel < 45   ~ "Ziel",
      angle_rel >= 45   & angle_rel < 135  ~ "links",
      angle_rel >= 135  | angle_rel < -135 ~ "gegenueber",
      angle_rel >= -135 & angle_rel < -45  ~ "rechts"
    ),
    sektor = factor(sektor, levels = c("Ziel", "links", "gegenueber", "rechts"))
  )

# Kontrolle zusammenführen (move_angle → angle_rel umbenennen für Konsistenz)
vektoren_control_combined <- bind_rows(
  vektoren_control_A.lixula  %>% mutate(species = "A.lixula"),
  vektoren_control_P.lividus %>% mutate(species = "P.lividus")
) %>%
  filter(!is.na(move_angle)) %>%
  rename(angle_rel = move_angle) %>%
  mutate(
    setup = "control",
    sektor = case_when(
      angle_rel >= -45  & angle_rel < 45   ~ "Ziel",
      angle_rel >= 45   & angle_rel < 135  ~ "links",
      angle_rel >= 135  | angle_rel < -135 ~ "gegenueber",
      angle_rel >= -135 & angle_rel < -45  ~ "rechts"
    ),
    sektor = factor(sektor, levels = c("Ziel", "links", "gegenueber", "rechts"))
  )








###################################MULTINOMIAL EXACT TESTS######################

# install.packages("EMT")  # nur einmal
library(EMT)

# --- Setup 1 + 2 pro Art × Setup ---------------------------
multinom_ergebnisse <- vektoren_combined %>%
  group_by(species, setup) %>%
  group_map(~ {
    haeuf <- table(factor(.x$sektor,
                          levels = c("Ziel", "links", "gegenueber", "rechts")))
    test <- multinomial.test(observed   = as.integer(haeuf),
                             prob       = rep(0.25, 4),
                             useChisq   = FALSE,
                             MonteCarlo = FALSE)
    tibble(
      n_trials    = sum(haeuf),
      Ziel        = haeuf[1],
      links       = haeuf[2],
      gegenueber  = haeuf[3],
      rechts      = haeuf[4],
      p_value     = round(test$p.value, 4),
      signifikant = ifelse(test$p.value < 0.05, "ja", "nein")
    )
  }) %>% bind_rows()

gruppe_keys <- vektoren_combined %>% group_by(species, setup) %>% group_keys()
multinom_ergebnisse <- bind_cols(gruppe_keys, multinom_ergebnisse)
cat("\n========== MULTINOMIAL EXACT TEST (Setup 1+2) ==========\n")
print(multinom_ergebnisse)




# --- Kontrolle pro Art ------------------------------------
multinom_ergebnisse_control <- vektoren_control_combined %>%
  group_by(species) %>%
  group_map(~ {
    haeuf <- table(factor(.x$sektor,
                          levels = c("Ziel", "links", "gegenueber", "rechts")))
    test <- multinomial.test(observed   = as.integer(haeuf),
                             prob       = rep(0.25, 4),
                             useChisq   = FALSE,
                             MonteCarlo = FALSE)
    tibble(
      n_trials    = sum(haeuf),
      Ziel        = haeuf[1],
      links       = haeuf[2],
      gegenueber  = haeuf[3],
      rechts      = haeuf[4],
      p_value     = round(test$p.value, 4),
      signifikant = ifelse(test$p.value < 0.05, "ja", "nein")
    )
  }) %>% bind_rows()

gruppen_control <- vektoren_control_combined %>% group_by(species) %>% group_keys()
multinom_ergebnisse_control <- bind_cols(gruppen_control, multinom_ergebnisse_control)
cat("\n========== MULTINOMIAL EXACT TEST (Kontrolle) ==========\n")
print(multinom_ergebnisse_control)









############################ TEIL 6: V-TEST (zirkuläre Statistik)###############

# install.packages("circular")  
library(circular)

# --- V-Test pro Art × Setup (Setup 1 + 2) ------------------
vtest_ergebnisse <- vektoren_combined %>%
  group_by(species, setup) %>%
  group_modify(~ {
    wc <- circular(.x$angle_rel,
                   units = "degrees", type = "angles", modulo = "asis")
    test <- rayleigh.test(wc, mu = circular(0, units = "degrees"))
    tibble(
      n_trials    = length(wc),
      mean_dir    = round(as.numeric(mean.circular(wc)), 1),
      r_length    = round(as.numeric(rho.circular(wc)), 3),
      V_statistic = round(as.numeric(test$statistic), 3),
      p_value     = round(test$p.value, 4),
      signifikant = ifelse(test$p.value < 0.05, "ja", "nein")
    )
  }) %>% ungroup()

cat("\n========== V-TEST (Rayleigh mit mu = 0°) ==========\n")
print(vtest_ergebnisse)




# --- Rayleigh-Test für Kontrolle (ohne mu, testet Uniformität) ---
rayleigh_control <- vektoren_control_combined %>%
  group_by(species) %>%
  group_modify(~ {
    wc <- circular(.x$angle_rel,
                   units = "degrees", type = "angles", modulo = "asis")
    test <- rayleigh.test(wc)
    tibble(
      n_trials    = length(wc),
      mean_dir    = round(as.numeric(mean.circular(wc)), 1),
      r_length    = round(as.numeric(rho.circular(wc)), 3),
      V_statistic = round(as.numeric(test$statistic), 3),
      p_value     = round(test$p.value, 4),
      signifikant = ifelse(test$p.value < 0.05, "ja", "nein")
    )
  }) %>% ungroup() %>%
  mutate(setup = "control")

cat("\n========== RAYLEIGH-TEST Kontrollen ==========\n")
print(rayleigh_control)





# --- Gesamttabelle: alle Tests zusammen --------------------
alle_tests <- bind_rows(
  vtest_ergebnisse %>% mutate(test = "V-Test (mu=0°)"),
  rayleigh_control %>% mutate(test = "Rayleigh (uniform)")
) %>%
  select(species, setup, test, n_trials, mean_dir, r_length,
         V_statistic, p_value, signifikant)

cat("\n========== GESAMTTABELLE aller Tests ==========\n")
print(alle_tests)

# Exporte
write_csv(vtest_ergebnisse,           "Ergebnisse_Vtest_pro_Gruppe.csv")
write_csv(vtest_gepoolt,              "Ergebnisse_Vtest_gepoolt.csv")
write_csv(multinom_ergebnisse,        "Ergebnisse_Multinomial_Setup12.csv")
write_csv(multinom_ergebnisse_control,"Ergebnisse_Multinomial_Kontrolle.csv")
write_csv(alle_tests,                 "Ergebnisse_alle_Tests.csv")







#PLOT Vtest
# Daten für den Plot vorbereiten

plot_vtest <- vektoren_combined %>%
  mutate(
    angle_rad = angle_rel * pi / 180,
    # Einzelpunkte am Rand des Einheitskreises
    x_dot = cos(angle_rad),
    y_dot = sin(angle_rad)
  )

# Mittelvektor pro Gruppe berechnen
mean_vectors <- vektoren_combined %>%
  group_by(species, setup) %>%
  summarise(
    winkel_circ = list(circular(angle_rel, units = "degrees",
                                type = "angles", modulo = "asis")),
    .groups = "drop"
  ) %>%
  mutate(
    mean_dir_deg = map_dbl(winkel_circ, ~ as.numeric(mean.circular(.x))),
    r_length     = map_dbl(winkel_circ, ~ rho.circular(.x)),
    mean_rad     = mean_dir_deg * pi / 180,
    xend         = r_length * cos(mean_rad),
    yend         = r_length * sin(mean_rad)
  ) %>%
  # V-Test-p-Werte dazu joinen
  left_join(vtest_ergebnisse %>% select(species, setup, p_value),
            by = c("species", "setup")) %>%
  mutate(
    label = paste0("mean = ", round(mean_dir_deg, 0), "°\n",
                   "r = ", round(r_length, 2), "\n",
                   "p = ", round(p_value, 3))
  )

# Referenzkreis
theta <- seq(0, 2*pi, length.out = 500)
circle <- data.frame(x = cos(theta), y = sin(theta))

# Zielpunkt-Position (0°)
ziel <- data.frame(x = 1, y = 0)





# Plot

p_vtest <- ggplot() +
  # Referenzkreis
  geom_path(data = circle, aes(x, y), color = "grey70", linewidth = 0.4) +
  # Achsenkreuz durch den Ursprung
  geom_hline(yintercept = 0, color = "grey85", linewidth = 0.3) +
  geom_vline(xintercept = 0, color = "grey85", linewidth = 0.3) +
  # Schwarzer Punkt (Ziel) bei 0°
  geom_point(data = ziel, aes(x, y), size = 5, color = "black") +
  # Einzeltrials als Punkte auf dem Kreis
  geom_point(data = plot_vtest, aes(x_dot, y_dot),
             size = 2.5, color = "steelblue", alpha = 0.7) +
  # Mittelvektor als roter Pfeil
  geom_segment(data = mean_vectors,
               aes(x = 0, y = 0, xend = xend, yend = yend),
               arrow = arrow(length = unit(0.3, "cm"), type = "closed"),
               color = "red", linewidth = 1.2) +
  # Label mit Statistik
  geom_text(data = mean_vectors,
            aes(x = -1.2, y = 1.15, label = label),
            hjust = 0, vjust = 1, size = 3.2, color = "grey20") +
  coord_equal(xlim = c(-1.3, 1.3), ylim = c(-1.3, 1.3)) +
  facet_grid(species ~ setup, labeller = label_both) +
  theme_void() +
  theme(strip.text = element_text(face = "bold", size = 11),
        plot.title = element_text(face = "bold", size = 13,
                                  margin = margin(b = 10)),
        plot.subtitle = element_text(size = 9, color = "grey40")) +
  ggtitle("V-Test: Konzentration der Bewegungsrichtungen",
          subtitle = paste0(
            "Schwarzer Punkt (rechts) = Zielrichtung (0°) | ",
            "Blaue Punkte = einzelne Trials | ",
            "Roter Pfeil = mittlerer Vektor (Länge = r)"
          ))

print(p_vtest)





# PLOT: Kontrolle (Rayleigh-Test)
# Daten vorbereiten
plot_control <- vektoren_control_combined %>%
  mutate(
    angle_rad = angle_rel * pi / 180,
    x_dot = cos(angle_rad),
    y_dot = sin(angle_rad)
  )

# Mittelvektor berechnen
mean_vectors_control <- vektoren_control_combined %>%
  group_by(species) %>%
  summarise(
    winkel_circ = list(
      circular(angle_rel,
               units = "degrees",
               type = "angles",
               modulo = "asis")
    ),
    .groups = "drop"
  ) %>%
  mutate(
    mean_dir_deg = map_dbl(winkel_circ, ~ as.numeric(mean.circular(.x))),
    r_length     = map_dbl(winkel_circ, ~ rho.circular(.x)),
    mean_rad     = mean_dir_deg * pi / 180,
    xend         = r_length * cos(mean_rad),
    yend         = r_length * sin(mean_rad)
  ) %>%
  left_join(
    rayleigh_control %>% select(species, p_value),
    by = "species"
  ) %>%
  mutate(
    label = paste0(
      "mean = ", round(mean_dir_deg, 0), "°\n",
      "r = ", round(r_length, 2), "\n",
      "p = ", round(p_value, 3)
    )
  )

# Plot
p_control <- ggplot() +
  geom_path(data = circle,
            aes(x, y),
            color = "grey70",
            linewidth = 0.4) +
  
  geom_hline(yintercept = 0,
             color = "grey85",
             linewidth = 0.3) +
  
  geom_vline(xintercept = 0,
             color = "grey85",
             linewidth = 0.3) +
  
  geom_point(
    data = plot_control,
    aes(x_dot, y_dot),
    size = 2.5,
    color = "steelblue",
    alpha = 0.7
  ) +
  
  geom_segment(
    data = mean_vectors_control,
    aes(x = 0, y = 0,
        xend = xend,
        yend = yend),
    arrow = arrow(length = unit(0.3, "cm"),
                  type = "closed"),
    color = "red",
    linewidth = 1.2
  ) +
  
  geom_text(
    data = mean_vectors_control,
    aes(x = -1.2,
        y = 1.15,
        label = label),
    hjust = 0,
    vjust = 1,
    size = 3.2
  ) +
  
  coord_equal(
    xlim = c(-1.3, 1.3),
    ylim = c(-1.3, 1.3)
  ) +
  
  facet_wrap(~species) +
  
  theme_void() +
  
  theme(
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 9)
  ) +
  
  ggtitle(
    "Rayleigh-Test: Kontrollgruppen",
    subtitle = "Blaue Punkte = einzelne Trials | Roter Pfeil = mittlerer Vektor"
  )

print(p_control)








# V-Test für Orientierung WEG vom schwarzen Punkt (180°)

vtest_avoidance <- vektoren_combined %>%
  group_by(species, setup) %>%
  group_modify(~ {
    
    wc <- circular(
      .x$angle_rel,
      units  = "degrees",
      type   = "angles",
      modulo = "asis"
    )
    
    test <- rayleigh.test(
      wc,
      mu = circular(180, units = "degrees")
    )
    
    tibble(
      n_trials    = length(wc),
      mean_dir    = round(as.numeric(mean.circular(wc)), 1),
      r_length    = round(as.numeric(rho.circular(wc)), 3),
      V_statistic = round(as.numeric(test$statistic), 3),
      p_value     = round(test$p.value, 4),
      signifikant = ifelse(test$p.value < 0.05, "ja", "nein")
    )
    
  }) %>%
  ungroup()

cat("\n========== V-TEST (mu = 180°) ==========\n")
print(vtest_avoidance)



