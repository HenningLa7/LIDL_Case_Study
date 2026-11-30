## Case Study Lidl - Empfehlung Eigenschaften neue Süßigkeit
# ______________________________________________________________________________


# 1) Vorbereitung --------------------------------------------------------------

rm (list = ls()) 
cat ("\14")      
graphics.off()

packages <- c("tidyverse", "psych")
for (i in packages){
  if(!require(i, character.only = TRUE)) install.packages(i)
  library(i, character.only = TRUE) 
  print(paste("Is package", i, "loaded?", i %in% loadedNamespaces()))
}


# 2) Datensatz -----------------------------------------------------------------

df = read.csv("Data/candy-data.csv")

head(df)                              # Korekt eingelesen
dim(df)                               # 85 Süßigkeiten auf 13 Variablen
apply(df, 2, anyNA)                   # Keine fehlenden Werte in df
unique(df$competitorname) |> length() # Alle Süßigkeiten einzigartig
describe(df[2:13])                    # Werte erscheinen plausibel  
apply(df[2:10], 2, table)             # Werte der dichotomen Variablen plausibel 
str(df)                               # Variablentypen sind korrekt zugewiesen

# 3) Datenaufbereitung ---------------------------------------------------------

# Bei Durchsicht der Daten sind zwei unplausible Süßigkeiten aufgetaucht:
df = df |>
  filter(competitorname != "One dime", competitorname != "One quarter")

# 3) Deskriptive Betrachtung  --------------------------------------------------

# 3.1 Häufigkeit der Eigenschaften ---------------------------------------------

# Häufigkeiten der binären Eigenschaften
features <- names(df)[2:10]

feature_freq <- df %>%
  summarise(across(all_of(features), ~ sum(.))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Feature",
    values_to = "Frequency"
  ) %>%
  mutate(
    Percentage = round(Frequency / nrow(df) * 100, 1),
    Feature = reorder(Feature, Frequency)
  )

feature_freq

# Visualisierung der Häufigkeiten
ggplot(feature_freq, aes(x = Feature, y = Frequency)) +
  geom_col(fill = "#0050AA", width = 0.7) +
  geom_text(aes(label = paste0(Frequency, " (", Percentage, "%)")),
            hjust = -0.1, size = 3.5) +
  coord_flip() +
  scale_y_continuous(limits = c(0, max(feature_freq$Frequency) * 1.2)) +
  labs(
    title = "Häufigkeit der Süßigkeiten-Eigenschaften",
    x = NULL,
    y = "Anzahl der Süßigkeiten"
  ) +
  theme_minimal(base_size = 12)


# 3.2 Eigenschaften und Beliebtheit --------------------------------------------

feature_win <- df %>%
  pivot_longer(
    cols = all_of(features),
    names_to = "Feature",
    values_to = "Present"
  ) %>%
  group_by(Feature, Present) %>%
  summarise(
    N = n(),
    Mean = mean(winpercent),
    SD = sd(winpercent),
    Median = median(winpercent),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = Present,
    values_from = c(N, Mean, SD, Median),
    names_glue = "{.value}_{Present}"
  ) %>%
  mutate(
    Mean_Difference = Mean_1 - Mean_0
  ) %>%
  arrange(desc(Mean_Difference))

df %>%
  pivot_longer(
    cols = all_of(features),
    names_to = "Feature",
    values_to = "Present"
  ) %>%
  mutate(
    Present = factor(Present, levels = c(0, 1),
                     labels = c("Nicht vorhanden", "Vorhanden"))
  ) %>%
  ggplot(aes(x = Present, y = winpercent, fill = Present)) +
  geom_boxplot(alpha = 0.8, width = 0.6, outlier.shape = 21) +
  facet_wrap(~ Feature, scales = "free_y", ncol = 3) +
  scale_fill_manual(values = c("#B8C7D9", "#0050AA")) +
  labs(
    title = "Beliebtheit nach Süßigkeiten-Eigenschaften",
    subtitle = "Verteilung des Winpercent bei vorhandenen und nicht vorhandenen Eigenschaften",
    x = NULL,
    y = "Winpercent",
    fill = "Eigenschaft"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    legend.position = "bottom",
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(size = 9)
  )


# 3.3 Bivariate Korrelationen --------------------------------------------------

cor_matrix <- cor(df[, 2:13], method = "pearson")

cor_long <- as.data.frame(as.table(cor_matrix)) %>%
  rename(
    Variable1 = Var1,
    Variable2 = Var2,
    Correlation = Freq
  )

ggplot(cor_long, aes(x = Variable1, y = Variable2, fill = Correlation)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Correlation, 2)), size = 2.8) +
  scale_fill_gradient2(
    low = "#B2182B",
    mid = "white",
    high = "#2166AC",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  labs(
    title = "Korrelationsmatrix der Süßigkeiten-Eigenschaften",
    x = NULL,
    y = NULL,
    fill = "Pearson r"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )


# 4) Lineare Regressionsmodelle ------------------------------------------------


# 4.1 Nur Haupteffekte ---------------------------------------------------------

# Modell nur mit Inhaltsstoffen und Preiskontrolle
model_1 <- lm(
  winpercent ~ chocolate + fruity + caramel + peanutyalmondy +
    nougat + crispedricewafer + sugarpercent + pricepercent,
  data = df
)
summary(model_1)

# Residuenplot
par(mfrow = c(2, 2))
plot(model_1)


# 4.2 Mit Interaktionseffekten -------------------------------------------------

# Kreuztabellen aller Eigenschaftspaare:

features <- c("chocolate", "fruity", "caramel", "peanutyalmondy",
              "nougat", "crispedricewafer")

pairs <- combn(features, 2, simplify = FALSE)

for (pair in pairs) {
  cat("\n", pair[1], "x", pair[2], "\n")
  print(table(df[[pair[1]]], df[[pair[2]]]))
}

# Inhaltlich plausible 2-fach-Interaktionen 
# (allerdings nur schwach besetzte Kategorien)
# - Chocolate × caramel
# - Chocolate × peanutyalmondy
# - Chocolate × nougat

# Modell mit 2-fach-Interaktionen:
model_interactions <- lm(
  winpercent ~ chocolate + fruity + caramel + peanutyalmondy +
    nougat + crispedricewafer + sugarpercent + pricepercent +
    chocolate:caramel +
    chocolate:peanutyalmondy +
    chocolate:nougat,
  data = df
)
summary(model_interactions)

# Residuenplot
par(mfrow = c(2, 2))
plot(model_interactions)

# Vergleich mit Basismodell
AIC(model_main, model_interactions)
anova(model_1, model_interactions)  # Interaktionsmodell nicht sign. besser


# 4.3 Mit allen Eigenschaften --------------------------------------------------

# Modell mit allen Eigenschaften und ohne Interaktionen
model_all <- lm(
  winpercent ~ chocolate + fruity + caramel +
    peanutyalmondy + nougat + crispedricewafer +
    hard + bar + pluribus + sugarpercent + pricepercent,
  data = df
)
summary(model_all)

# Residuenplot
par(mfrow = c(2, 2))
plot(model_all)


# 5) Plots für Management











