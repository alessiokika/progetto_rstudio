# =============================================================================
# GRAFICO DEL DOMINIO DI UNA FUNZIONE
# Script R per visualizzare il dominio di funzioni matematiche
# =============================================================================

# Carica le librerie necessarie (installa se non presenti)
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("dplyr")) install.packages("dplyr")

library(ggplot2)
library(dplyr)

# =============================================================================
# FUNZIONE PRINCIPALE: Calcola e visualizza il dominio
# =============================================================================

# Definisci la tua funzione qui (MODIFICA QUESTA PARTE)
# Esempi comuni:
# f <- function(x) sqrt(x)           # Dominio: x >= 0
# f <- function(x) 1/x               # Dominio: x != 0
# f <- function(x) log(x)            # Dominio: x > 0
# f <- function(x) sqrt(4 - x^2)     # Dominio: -2 <= x <= 2
# f <- function(x) 1/sqrt(x - 1)     # Dominio: x > 1

# FUNZIONE DA ANALIZZARE (cambia questa!)
f <- function(x) sqrt(x - 1)  # Dominio: x >= 1

# =============================================================================
# PARAMETRI DEL GRAFICO
# =============================================================================

x_min <- -5      # Limite inferiore asse x
x_max <- 10      # Limite superiore asse x
n_punti <- 1000  # Numero di punti per il calcolo

# =============================================================================
# CALCOLO DEL DOMINIO
# =============================================================================

# Crea una sequenza di punti
x_valori <- seq(x_min, x_max, length.out = n_punti)

# Calcola i valori della funzione (con gestione errori)
calcola_sicuro <- function(x) {
  tryCatch(
    {
      risultato <- f(x)
      if (is.finite(risultato) && !is.complex(risultato)) {
        return(risultato)
      } else {
        return(NA)
      }
    },
    error = function(e) NA,
    warning = function(w) {
      suppressWarnings({
        risultato <- f(x)
        if (is.finite(risultato)) risultato else NA
      })
    }
  )
}

# Applica la funzione a tutti i punti
y_valori <- sapply(x_valori, calcola_sicuro)

# Crea il dataframe
dati <- data.frame(x = x_valori, y = y_valori)

# Identifica i punti nel dominio
dati$nel_dominio <- !is.na(dati$y)

# =============================================================================
# GRAFICO 1: Visualizzazione del Dominio sull'asse X
# =============================================================================

grafico_dominio <- ggplot(dati) +
  # Colora l'asse x in base al dominio
  geom_segment(
    data = dati %>% filter(nel_dominio),
    aes(x = x, xend = x, y = -0.5, yend = 0.5),
    color = "forestgreen",
    size = 1.5,
    alpha = 0.7
  ) +
  geom_segment(
    data = dati %>% filter(!nel_dominio),
    aes(x = x, xend = x, y = -0.5, yend = 0.5),
    color = "red",
    size = 1.5,
    alpha = 0.3
  ) +
  # Linea dell'asse x
  geom_hline(yintercept = 0, color = "black", size = 0.5) +
  # Etichette
  labs(
    title = "Dominio della Funzione",
    subtitle = "Verde = nel dominio | Rosso = escluso dal dominio",
    x = "x",
    y = ""
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank()
  ) +
  coord_cartesian(ylim = c(-1, 1))

print(grafico_dominio)

# =============================================================================
# GRAFICO 2: Funzione con evidenziazione del dominio
# =============================================================================

grafico_funzione <- ggplot(dati %>% filter(nel_dominio), aes(x = x, y = y)) +
  # Grafico della funzione
  geom_line(color = "blue", size = 1.2) +
  # Evidenzia il dominio sull'asse x
  geom_rug(sides = "b", color = "forestgreen", alpha = 0.5) +
  # Assi
  geom_hline(yintercept = 0, color = "gray40", linetype = "dashed") +
  geom_vline(xintercept = 0, color = "gray40", linetype = "dashed") +
  # Etichette
  labs(
    title = "Grafico della Funzione f(x) = sqrt(x - 1)",
    subtitle = paste("Dominio: x >=", 1),
    x = "x",
    y = "f(x)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 12, color = "forestgreen")
  )

print(grafico_funzione)

# =============================================================================
# GRAFICO 3: Intervalli del dominio (rappresentazione classica)
# =============================================================================

# Trova gli estremi del dominio
punti_dominio <- dati %>% filter(nel_dominio)

if (nrow(punti_dominio) > 0) {
  x_dom_min <- min(punti_dominio$x)
  x_dom_max <- max(punti_dominio$x)

  cat("\n========================================\n")
  cat("RISULTATI ANALISI DOMINIO\n")
  cat("========================================\n")
  cat("Estremo inferiore del dominio:", x_dom_min, "\n")
  cat("Estremo superiore del dominio:", x_dom_max, "\n")
  cat("Intervallo analizzato: [", x_min, ",", x_max, "]\n")
  cat("========================================\n")
}

# Grafico con intervallo del dominio evidenziato
grafico_intervallo <- ggplot() +
  # Area del dominio
  annotate(
    "rect",
    xmin = x_dom_min, xmax = x_dom_max,
    ymin = -0.3, ymax = 0.3,
    fill = "lightgreen", alpha = 0.5
  ) +
  # Linea dell'asse x
  geom_segment(
    aes(x = x_min, xend = x_max, y = 0, yend = 0),
    arrow = arrow(length = unit(0.3, "cm")),
    color = "black"
  ) +
  # Punti estremi del dominio
  geom_point(
    aes(x = x_dom_min, y = 0),
    size = 4, shape = 21, fill = "forestgreen", color = "black"
  ) +
  # Etichetta punto
  annotate(
    "text",
    x = x_dom_min, y = -0.5,
    label = paste0("x = ", round(x_dom_min, 2)),
    size = 4
  ) +
  # Freccia verso +infinito (se il dominio si estende)
  annotate(
    "text",
    x = x_dom_max, y = 0.5,
    label = expression(+infinity),
    size = 5
  ) +
  # Notazione intervallo
  annotate(
    "text",
    x = (x_dom_min + x_dom_max) / 2, y = 0.7,
    label = paste0("Dominio: [", round(x_dom_min, 2), ", +", expression(infinity), ")"),
    size = 5, fontface = "bold"
  ) +
  labs(
    title = "Rappresentazione del Dominio",
    x = "x",
    y = ""
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  coord_cartesian(xlim = c(x_min, x_max), ylim = c(-1, 1))

print(grafico_intervallo)

# =============================================================================
# SALVA I GRAFICI (opzionale)
# =============================================================================

# Decommenta le righe seguenti per salvare i grafici
# ggsave("dominio.png", grafico_dominio, width = 10, height = 4)
# ggsave("funzione.png", grafico_funzione, width = 10, height = 6)
# ggsave("intervallo.png", grafico_intervallo, width = 10, height = 4)

cat("\n>> Grafici generati con successo!\n")
cat(">> Per salvare i grafici, decommenta le righe ggsave() nello script.\n")
