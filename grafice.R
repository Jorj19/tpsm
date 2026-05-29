# grafice.R
library(ggplot2)

# ==========================================
# GRAFICE 1D
# ==========================================

# Histograma pentru X (Urmează să adăugăm densitatea teoretică)
plot_histograma_X <- function(vector_X, nume_distributie) {
  df <- data.frame(valori = vector_X)
  
  ggplot(df, aes(x = valori)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "steelblue", color = "white") +
    theme_minimal() +
    labs(title = paste("Histograma X - Repartiția", nume_distributie), 
         x = "Valori X", 
         y = "Densitate")
}

# Histograma pentru Y = g(X)
plot_histograma_Y <- function(vector_Y, nume_transformare) {
  # Eliminăm NA-urile (în caz că a fost logaritm din numere negative)
  vector_Y <- na.omit(vector_Y)
  df <- data.frame(valori = vector_Y)
  
  ggplot(df, aes(x = valori)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "darkorange", color = "white") +
    geom_density(color = "darkred", linewidth = 1, linetype = "dashed") +
    theme_minimal() +
    labs(title = paste("Histograma Y =", nume_transformare), 
         x = "Valori Y", 
         y = "Densitate")
}

# ==========================================
# GRAFICE 2D
# ==========================================

# Scatterplot pentru X și Y
# Parametrul 'df_bivariat' primește exact data.frame-ul returnat de funcția generate_bivariate_normal() din helpers.R
plot_scatter_2D <- function(df_bivariat, rho) {
  ggplot(df_bivariat, aes(x = X, y = Y)) +
    geom_point(alpha = 0.5, color = "darkcyan") +
    theme_minimal() +
    labs(title = paste("Scatterplot (X, Y) | Corelație \u03c1 =", rho), 
         x = "Valori X", 
         y = "Valori Y")
}

# Histograma pentru Z = h(X, Y)
plot_histograma_Z <- function(vector_Z, nume_transformare) {
  df <- data.frame(valori = vector_Z)
  
  ggplot(df, aes(x = valori)) +
    geom_histogram(aes(y = ..density..), bins = 30, fill = "purple", color = "white") +
    theme_minimal() +
    labs(title = paste("Histograma Z =", nume_transformare), 
         x = "Valori Z", 
         y = "Densitate")
}