library(MASS)
library(shiny)

# ==========================================
# 1. VALIDARE PARAMETRI (1D)
# ==========================================
validate_parameters_1d <- function(dist, params) {
  
  if(dist == "Normala") {
    shiny::validate(
      shiny::need(params$sigma > 0, "Eroare: Deviația standard (sigma) trebuie să fie strict pozitivă (> 0).")
    )
  }
  
  if(dist == "Exponentiala") {
    shiny::validate(
      shiny::need(params$lambda > 0, "Eroare: Parametrul lambda trebuie să fie strict pozitiv (> 0).")
    )
  }
  
  if(dist == "Uniforma") {
    shiny::validate(
      shiny::need(params$a < params$b, "Eroare: Limita inferioară 'a' trebuie să fie strict mai mică decât 'b'.")
    )
  }
  
  if(dist == "Gamma") {
    shiny::validate(
      shiny::need(params$shape > 0, "Eroare: Parametrul alpha (shape) trebuie să fie > 0."),
      shiny::need(params$scale > 0, "Eroare: Parametrul theta (scale) trebuie să fie > 0.")
    )
  }
}

# ==========================================
# 2. GENERARE VARIABILĂ ALEATOARE X (1D)
# ==========================================
generate_distribution_1d <- function(dist, n, params) {
  
  # Validăm parametrii înainte de a genera
  validate_parameters_1d(dist, params)
  
  switch(dist,
         "Normala"      = rnorm(n, mean = params$mu, sd = params$sigma),
         "Exponentiala" = rexp(n, rate = params$lambda),
         "Uniforma"     = runif(n, min = params$a, max = params$b),
         "Gamma"        = rgamma(n, shape = params$shape, scale = params$scale)
  )
}

# ==========================================
# 3. TRANSFORMARE 1D: Y = g(X)
# ==========================================
transform_1d <- function(x, type) {
  
  switch(type,
         "x^2"     = x^2,
         "|x|"     = abs(x),
         "log(x)"  = {
           # Înlocuim cu NA valorile nepermise. 
           # Shiny UI poate afișa un avertisment separat verificând dacă există NA-uri.
           ifelse(x > 0, log(x), NA)
         },
         "exp(x)"  = exp(x),
         "sigmoid" = 1 / (1 + exp(-x))
  )
}

# ==========================================
# 4. STATISTICI DESCRIPTIVE (Unidimensionale)
# ==========================================
compute_stats_1d <- function(x) {
  
  # Eliminăm NA-urile pentru a nu strica calculele (ex: de la logaritm)
  x_valid <- na.omit(x)
  
  list(
    mean     = mean(x_valid),
    variance = var(x_valid),
    sd       = sd(x_valid),
    
    min      = min(x_valid),
    q1       = quantile(x_valid, 0.25, names = FALSE),
    median   = median(x_valid),
    q3       = quantile(x_valid, 0.75, names = FALSE),
    max      = max(x_valid)
  )
}

# ==========================================
# 5. GENERARE NORMALĂ BIDIMENSIONALĂ
# ==========================================
generate_bivariate_normal <- function(n, mux, muy, sigx, sigy, rho) {
  
  # Validare elegantă pentru mediul Shiny
  shiny::validate(
    shiny::need(sigx > 0 && sigy > 0, "Eroare: Deviațiile standard (sigma X, sigma Y) trebuie să fie > 0."),
    shiny::need(rho > -1 && rho < 1, "Eroare: Coeficientul de corelație (rho) trebuie să fie cuprins în intervalul (-1, 1).")
  )
  
  Sigma <- matrix(
    c(sigx^2,            rho * sigx * sigy,
      rho * sigx * sigy, sigy^2),
    nrow = 2
  )
  
  # Generăm eșantionul
  sample_data <- MASS::mvrnorm(n, mu = c(mux, muy), Sigma = Sigma)
  
  # Returnăm un data.frame pentru a fi extrem de ușor de plotat cu ggplot2
  return(data.frame(X = sample_data[, 1], Y = sample_data[, 2]))
}

# ==========================================
# 6. TRANSFORMARE 2D: Z = h(X,Y)
# ==========================================
transform_2d <- function(X, Y, type) {
  
  switch(type,
         "X+Y"           = X + Y,
         "X-Y"           = X - Y,
         "X*Y"           = X * Y,
         "sqrt(X^2+Y^2)" = sqrt(X^2 + Y^2)
  )
}

# ==========================================
# 7. STATISTICI BIDIMENSIONALE
# ==========================================
compute_bivariate_stats <- function(X, Y) {
  
  # Ne asigurăm că excludem perechile unde ar putea exista NA-uri izolate
  valid_indices <- complete.cases(X, Y)
  X_clean <- X[valid_indices]
  Y_clean <- Y[valid_indices]
  
  list(
    cov_xy = cov(X_clean, Y_clean),
    cor_xy = cor(X_clean, Y_clean)
  )
}