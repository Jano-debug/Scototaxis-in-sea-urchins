
#############################Covering Behavior Analysis#########################
################################################################################

# Pakete laden

library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)



###################### Daten einlesen########################################### 
df_raw <- read_excel("Covering_behavior.xlsx", sheet = "Tabelle2")


print(head(df_raw, 10))
print(str(df_raw))


# Daten bereinigen 

df <- df_raw %>%
  # Spaltennamen vereinheitlichen
  rename(
    id       = sample_ID,
    species  = species,
    material = material,
    daytime  = daytime
  ) %>%
  # sample_size ist leer -> entfernen
  select(id, species, material, daytime) %>%
  # Artbezeichnungen vereinheitlichen
  mutate(species = case_when(
    grepl("lixula",  species, ignore.case = TRUE) ~ "A. lixula",
    grepl("lividus", species, ignore.case = TRUE) ~ "P. lividus",
    TRUE ~ species
  )) %>%
  # Material bereinigen: Leerzeichen trimmen, Kleinschreibung
  mutate(material_clean = tolower(trimws(material))) %>%
  # Materialien kategorisieren
  mutate(material_cat = case_when(
    grepl("seagras|seegras|posidonia", material_clean) ~ "Seagras",
    grepl("patella|shell",             material_clean) ~ "Patella shell",
    grepl("plankton|net",              material_clean) ~ "Plankton net",
    grepl("stone",                     material_clean) ~ "Stone",
    is.na(material_clean)                              ~ NA_character_,
    TRUE                                               ~ "Other"
  )) %>%
  # Hat ein Tier gecovert? (TRUE wenn material vorhanden)
  # Wir brauchen eine Spalte pro Individuum
  mutate(covered = !is.na(material_cat))

print("Bereinigte Daten:")
print(df)


# Pro-Individuum-Tabelle 
# Eine Zeile pro Tier, mit Info ob gecovert + alle verwendeten Materialien

df_individual <- df %>%
  group_by(id, species) %>%
  summarise(
    covered        = any(covered),
    n_materials    = sum(!is.na(material_cat)),
    materials_used = paste(na.omit(material_cat), collapse = "; "),
    daytime        = first(daytime),
    .groups = "drop"
  ) %>%
  mutate(materials_used = ifelse(materials_used == "", NA, materials_used))

print("Pro-Individuum-Tabelle:")
print(df_individual)



##############################AUSWERTUNG: Covering-Rate pro Art#################
# Wie viele Individuen haben überhaupt gecovert?


covering_rate <- df_individual %>%
  group_by(species) %>%
  summarise(
    n_total   = n(),
    n_covered = sum(covered),
    n_not     = sum(!covered),
    pct       = round(n_covered / n_total * 100, 1)
  )

print("Covering-Rate pro Art:")
print(covering_rate)

# Fisher's Exact Test: Unterschied zwischen den Arten signifikant?
contingency_table <- matrix(
  c(covering_rate$n_covered, covering_rate$n_not),
  nrow = 2,
  dimnames = list(
    c("A. lixula", "P. lividus"),
    c("covered", "not covered")
  )
)
print("Kontingenztafel:")
print(contingency_table)

fisher_result <- fisher.test(contingency_table)
print("Fisher's Exact Test:")
print(fisher_result)

# Plot 1: Covering-Rate
# Daten für Plot vorbereiten: long format mit covered/not covered
p1_data <- covering_rate %>%
  pivot_longer(cols = c(n_covered, n_not),
               names_to = "status", values_to = "count") %>%
  mutate(
    status = recode(status,
                    "n_covered" = "Covered",
                    "n_not"     = "Not covered"),
    # Farbe: dunkel = covered, hell = not covered
    fill_color = case_when(
      species == "A. lixula"  & status == "Covered"     ~ "#d95f02",
      species == "A. lixula"  & status == "Not covered" ~ "#f5b98a",
      species == "P. lividus" & status == "Covered"     ~ "#1b9e77",
      species == "P. lividus" & status == "Not covered" ~ "#8dd3c0"
    )
  )

p1 <- ggplot(p1_data, aes(x = species, y = count, fill = fill_color)) +
  geom_bar(stat = "identity", position = "stack", color = "white", linewidth = 0.4) +
  scale_fill_identity(
    guide  = "legend",
    labels = c("#d95f02" = "A. lixula – covered",
               "#f5b98a" = "A. lixula – not covered",
               "#1b9e77" = "P. lividus – covered",
               "#8dd3c0" = "P. lividus – not covered"),
    breaks = c("#d95f02", "#f5b98a", "#1b9e77", "#8dd3c0")
  ) +
  scale_y_continuous(breaks = scales::breaks_pretty()) +
  labs(
    title    = "Covering rate per species",
    subtitle = paste0("Fisher's Exact Test: p = ", round(fisher_result$p.value, 3)),
    x        = "Species",
    y        = "Number of individuals",
    fill     = ""
  ) +
  theme_classic(base_size = 13) +
  theme(legend.position = "bottom")

print(p1)
ggsave("plot1_covering_rate.png", p1, width = 6, height = 5, dpi = 300)



######################AUSWERTUNG: Materialnutzung pro Art#######################
#  Welches Material wurde wie oft verwendet?


material_counts <- df %>%
  filter(!is.na(material_cat)) %>%
  group_by(species, material_cat) %>%
  summarise(count = n(), .groups = "drop")

print("Materialnutzung pro Art:")
print(material_counts)

# Plot 2: Materialnutzung
p2 <- ggplot(material_counts,
             aes(x = material_cat, y = count, fill = species)) +
  geom_bar(stat = "identity", position = "dodge", color = "white", linewidth = 0.3) +
  scale_fill_manual(values = c("A. lixula" = "#d95f02", "P. lividus" = "#1b9e77")) +
  labs(
    title = "Material use per species",
    x     = "Material",
    y     = "Number of uses",
    fill  = "Species"
  ) +
  theme_classic(base_size = 13) +
  theme(legend.position = "bottom",
        axis.text.x = element_text(angle = 20, hjust = 1))

print(p2)
ggsave("plot2_material_use.png", p2, width = 7, height = 5, dpi = 300)







####################AUSWERTUNG: Anzahl Materialien pro Individuum###############
#  Hat eine Art mehr Objekte aufgenommen als die andere?


# Nur Tiere die gecovert haben
n_mat_covered <- df_individual %>%
  filter(covered == TRUE)

print("Anzahl Materialien pro Individuum (nur covernde Tiere):")
print(n_mat_covered %>% select(id, species, n_materials, materials_used))

# Mittelwert pro Art
n_mat_summary <- n_mat_covered %>%
  group_by(species) %>%
  summarise(
    mean_n = round(mean(n_materials), 2),
    sd_n   = round(sd(n_materials), 2),
    n      = n()
  )
print(n_mat_summary)

# Wilcoxon-Test (besser als t-Test bei kleinen Gruppen)
wilcox_result <- wilcox.test(n_materials ~ species, data = n_mat_covered,
                              exact = FALSE)
print("Wilcoxon-Test (Anzahl Materialien zwischen Arten):")
print(wilcox_result)



# Plot 3: Boxplot Anzahl Materialien
p3 <- ggplot(n_mat_covered, aes(x = species, y = n_materials, fill = species)) +
  geom_boxplot(alpha = 0.7, outlier.shape = NA) +
  geom_jitter(width = 0.1, size = 2.5, alpha = 0.8, color = "black") +
  scale_fill_manual(values = c("A. lixula" = "#d95f02", "P. lividus" = "#1b9e77")) +
  labs(
    title    = "Number of materials used per individual",
    subtitle = paste0("Wilcoxon test: p = ", round(wilcox_result$p.value, 3)),
    x        = "Species",
    y        = "Number of materials",
    fill     = "Species"
  ) +
  theme_classic(base_size = 13) +
  theme(legend.position = "none")

print(p3)
ggsave("plot3_n_materials.png", p3, width = 6, height = 5, dpi = 300)



#############################ZUSAMMENFASSUNG####################################


cat("\n========== ZUSAMMENFASSUNG ==========\n")
cat("\n1. Covering-Rate:\n")
for (i in 1:nrow(covering_rate)) {
  cat(sprintf("   %s: %d/%d Individuen gecovert (%.1f%%)\n",
              covering_rate$species[i],
              covering_rate$n_covered[i],
              covering_rate$n_total[i],
              covering_rate$pct[i]))
}
cat(sprintf("   Fisher's Exact Test: p = %.3f\n", fisher_result$p.value))

cat("\n2. Bevorzugtes Material:\n")
for (sp in unique(material_counts$species)) {
  top <- material_counts %>%
    filter(species == sp) %>%
    arrange(desc(count)) %>%
    slice(1)
  cat(sprintf("   %s: '%s' (%dx)\n", sp, top$material_cat, top$count))
}

cat("\n3. Mittlere Anzahl Materialien (nur covernde Tiere):\n")
for (i in 1:nrow(n_mat_summary)) {
  cat(sprintf("   %s: %.2f ± %.2f (n=%d)\n",
              n_mat_summary$species[i],
              n_mat_summary$mean_n[i],
              n_mat_summary$sd_n[i],
              n_mat_summary$n[i]))
}
cat(sprintf("   Wilcoxon-Test: p = %.3f\n", wilcox_result$p.value))
cat("\n=====================================\n")
