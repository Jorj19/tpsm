# ==========================================
# SCRIPT DE TESTARE (test.R) - COMPLET
# ==========================================

# Încărcăm pachetele necesare
library(MASS)
library(shiny)

# Încărcăm funcțiile din fișierele externe
source("helpers.R")
source("grafice.R")

cat("=== ÎNCEPERE TESTARE ===\n\n")

# ------------------------------------------
# TEST 1: Generare și Statistici 1D (Normala)
# ------------------------------------------
cat("--- TEST 1: Generare X ~ Normala(0, 1) ---\n")
params_norm <- list(mu = 0, sigma = 1)
x_norm <- generate_distribution_1d(dist = "Normala", n = 1000, params = params_norm)

cat("Statistici descriptive pentru X:\n")
stats_x <- compute_stats_1d(x_norm)
print(stats_x)

# Graficul TĂU
print(plot_histograma_X(x_norm, "Normala"))

# ------------------------------------------
# TEST 2: Transformare 1D Y = X^2
# ------------------------------------------
cat("\n--- TEST 2: Transformare Y = X^2 ---\n")
y_sq <- transform_1d(x_norm, type = "x^2")

cat("Statistici descriptive pentru Y:\n")
stats_y <- compute_stats_1d(y_sq)
print(stats_y)

# Graficul TĂU
print(plot_histograma_Y(y_sq, "Y = X^2"))

# ------------------------------------------
# TEST 3: Transformare 1D Y = log(X) (Testare NA)
# ------------------------------------------
cat("\n--- TEST 3: Transformare Y = log(X) ---\n")
cat("Aici ar trebui să vedem valori NA eliminate din calcule (deoarece X are valori negative):\n")
y_log <- transform_1d(x_norm, type = "log(x)")
stats_log <- compute_stats_1d(y_log)
print(stats_log)

# ------------------------------------------
# TEST 4: Generare Normală Bidimensională
# ------------------------------------------
cat("\n--- TEST 4: Generare (X, Y) ~ Normala Bivariata ---\n")
biv_data <- generate_bivariate_normal(n = 1000, mux = 10, muy = 20, sigx = 2, sigy = 3, rho = 0.7)

cat("Primele 6 perechi generate:\n")
print(head(biv_data))

# Graficul TĂU
print(plot_scatter_2D(biv_data, rho = 0.7))

# ------------------------------------------
# TEST 5: Statistici Bivariate (Covarianță și Corelație)
# ------------------------------------------
cat("\n--- TEST 5: Calcul Covarianta si Corelatie empirica ---\n")
biv_stats <- compute_bivariate_stats(biv_data$X, biv_data$Y)
cat("Covarianța teoretică ar trebui să fie aprox: 0.7 * 2 * 3 = 4.2\n")
cat("Corelația teoretică ar trebui să fie aprox: 0.7\n")
cat("Valori obținute din eșantion:\n")
print(biv_stats)

# ------------------------------------------
# TEST 6: Transformare 2D Z = X + Y
# ------------------------------------------
cat("\n--- TEST 6: Transformare 2D Z = X + Y ---\n")
z_sum <- transform_2d(biv_data$X, biv_data$Y, type = "X+Y")

cat("Statistici pentru Z = X + Y:\n")
stats_z <- compute_stats_1d(z_sum)
print(stats_z)

# Graficul TĂU
print(plot_histograma_Z(z_sum, "Z = X + Y"))

cat("\n=== TESTARE FINALIZATĂ ===\n")