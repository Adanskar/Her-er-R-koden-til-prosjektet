# Install and load required packages
library(rjags)
library(pkgbuild)
has_rtools(debug = TRUE)

packages <- c("readxl", "dplyr", "tidyr", "rstan", "brms", "tidyverse", "bayesplot","ggplot2", "bayesplot", "Rtools","rjags")
installed <- rownames(installed.packages())
for (pkg in packages) {
  if (!(pkg %in% installed)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

# Set working directory to folder containing Excel files
setwd("C:/Users/adans/OneDrive - Universitetet i Agder/Sattestikk/simulator/simulator")

# List of Excel files (no "simulator/" prefix needed)
files <- c(
  "3 Hybrid EA.xlsx", "3 Hybrid JS.xlsx", "5 Iron EA.xlsx", "5 Iron JS.xlsx",
  "6 Iron EA.xlsx", "6 Iron JS.xlsx", "7 Iron EA.xlsx", "7 Iron JS.xlsx",
  "8 Iron EA.xlsx", "8 Iron JS.xlsx", "9 Iron EA.xlsx", "9 Iron JS.xlsx", "9Iron EA.xlsx",
  "50 Wedge EA.xlsx", "50 Wedge JS.xlsx", "56 Wedge EA2.xlsx", "56 Wedge JS.xlsx",
  "60 Wedge EA.xlsx", "60 Wedge JS.xlsx", "Driver EA.xlsx", "Driver JS.xlsx",
  "P-Wedge EA.xlsx", "P-Wedge JS.xlsx"
)

# Function to extract player and club from filename
extract_info <- function(filename) {
  name <- sub("\\.xlsx$", "", filename)
  name <- gsub("-", " ", name)
  name <- gsub("\\s+", " ", name)
  name <- trimws(name)
  player_match <- regmatches(name, regexpr("([A-Za-z]{2})\\d?$", name))
  player <- toupper(gsub("\\d", "", player_match))
  club <- sub("([A-Za-z]{2})\\d?$", "", name)
  club <- trimws(club)
  return(list(player = player, club = club))
}

# Function to clean and standardize one file
clean_golf_data <- function(filepath) {
  data <- read_excel(filepath)
  names(data) <- trimws(gsub("\\s+", " ", names(data)))
  
  # Rename columns based on exact matches
  names(data)[grep("Total \\(m\\)", names(data), ignore.case = TRUE)] <- "Total_m"
  names(data)[grep("Carry \\(m\\)", names(data), ignore.case = TRUE)] <- "Carry_m"
  names(data)[grep("Club Speed \\(m/s\\)", names(data), ignore.case = TRUE)] <- "Club_Speed_ms"
  names(data)[grep("Ball Speed \\(m/s\\)", names(data), ignore.case = TRUE)] <- "Ball_Speed_ms"
  names(data)[grep("^Side$", names(data), ignore.case = TRUE)] <- "Side"
  names(data)[grep("Side Tot.*\\(m\\)", names(data), ignore.case = TRUE)] <- "Side_Tot_m"
  
  # Rename shot column
  shot_col <- grep("^Driver|^60|^56|^50|^9|^8|^7|^6|^5|^3|^P", names(data))[1]
  if (!is.na(shot_col)) names(data)[shot_col] <- "Shot"
  
  # Keep only relevant columns
  cols_to_keep <- c("Shot", "Total_m", "Carry_m", "Club_Speed_ms",
                    "Ball_Speed_ms", "Side", "Side_Tot_m")
  existing_cols <- intersect(cols_to_keep, names(data))
  data <- data[, existing_cols, drop = FALSE]
  
  # Clean shot numbers
  if ("Shot" %in% names(data)) {
    data <- dplyr::filter(data, !grepl("Average|Consistency", Shot, ignore.case = TRUE))
    data$Shot <- as.numeric(gsub("[^0-9]", "", data$Shot))
  }
  
  # Convert numeric columns
  numeric_cols <- c("Total_m", "Carry_m", "Club_Speed_ms",
                    "Ball_Speed_ms", "Side", "Side_Tot_m")
  for (col in numeric_cols) {
    if (col %in% names(data)) {
      data[[col]] <- gsub(",", ".", as.character(data[[col]]))
      data[[col]] <- suppressWarnings(as.numeric(data[[col]]))
    }
  }
  
  # Add player and club info
  info <- extract_info(basename(filepath))
  data$Player <- info$player
  data$Club <- info$club
  
  data <- dplyr::select(data, Player, Club, Shot, everything())
  return(data)
}

# Process all files and combine into one dataset
all_data_list <- list()
for (file in files) {
  if (file.exists(file)) {
    cat("Processing:", file, "\n")
    tryCatch({
      cleaned <- clean_golf_data(file)
      if (!is.null(cleaned)) {
        all_data_list[[file]] <- cleaned
      }
    }, error = function(e) {
      cat("Error processing", file, ":", conditionMessage(e), "\n")
    })
  } else {
    cat("File not found:", file, "\n")
  }
}

golf_data <- bind_rows(all_data_list)
cat("\nKolonner i golf_data:\n")
print(names(golf_data))

if (!"Carry_m" %in% names(golf_data)) {
  stop("❌ Kolonnen 'Carry_m' finnes ikke i golf_data. Sjekk clean_golf_data().")
}

# Lagre renset data
write.csv(golf_data, "golf_data_cleaned.csv", row.names = FALSE)

# Forbered data for modell
gp_data <- golf_data %>%
  filter(!is.na(Carry_m)) %>%
  mutate(
    Player_numeric = ifelse(Player == "EA", 1, 0),
    Shot_standardized = scale(Shot)[,1]
  ) %>%
  select(Player, Club, Shot, Shot_standardized, Carry_m, Player_numeric)

gp_data <- na.omit(gp_data)

# Kjør GP-modell

library(tidyverse)
library(rjags)
library(coda)

# Forbered data
carry_data <- golf_data %>%
  rename_with(~ gsub("\\s*\\(|\\)", "", .x)) %>%
  rename_with(~ gsub("\\s+", "_", .x)) %>%
  filter(!is.na(Carry_m))

# Separate data for EA and JS
ea_carry <- carry_data %>% filter(Player == "EA") %>% pull(Carry_m)
js_carry <- carry_data %>% filter(Player == "JS") %>% pull(Carry_m)

# JAGS model for comparing means
model_string_1 <- "
model {
  # Likelihood
  for (i in 1:n_ea) {
    y_ea[i] ~ dnorm(mu_ea, tau_ea)
  }
  for (j in 1:n_js) {
    y_js[j] ~ dnorm(mu_js, tau_js)
  }
  
  # Priors
  mu_ea ~ dnorm(150, 0.001)    # Prior for EA mean
  mu_js ~ dnorm(150, 0.001)    # Prior for JS mean
  tau_ea ~ dgamma(0.01, 0.01)  # Prior for EA precision
  tau_js ~ dgamma(0.01, 0.01)  # Prior for JS precision
  
  # Derived quantities
  sigma_ea <- 1 / sqrt(tau_ea)
  sigma_js <- 1 / sqrt(tau_js)
  diff_means <- mu_ea - mu_js
}
"

# Prepare data for JAGS
data_jags_1 <- list(
  y_ea = ea_carry,
  y_js = js_carry,
  n_ea = length(ea_carry),
  n_js = length(js_carry)
)

# Parameters to monitor
params_1 <- c("mu_ea", "mu_js", "sigma_ea", "sigma_js", "diff_means")

# Run JAGS
model_1 <- jags.model(textConnection(model_string_1), 
                      data = data_jags_1, 
                      n.chains = 4, 
                      quiet = TRUE)

update(model_1, 5000)  # Burn-in

samples_1 <- coda.samples(model_1, 
                          variable.names = params_1, 
                          n.iter = 10000)

# Results
summary(samples_1)

# Extract samples for analysis
samples_df_1 <- as.data.frame(as.matrix(samples_1))

# Probability EA carries further
prob_ea_further <- mean(samples_df_1$diff_means > 0)
cat("\nProbability EA carries further than JS:", round(prob_ea_further * 100, 2), "%\n")

# 95% Credible Interval for difference
ci_diff <- quantile(samples_df_1$diff_means, c(0.025, 0.975))
cat("95% CI for difference (EA - JS):", round(ci_diff, 2), "meters\n")

# Visualization
ggplot(samples_df_1, aes(x = diff_means)) +
  geom_density(fill = "skyblue", alpha = 0.6) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Posterior: Forskjell i slaglengde (EA - JS)",
       x = "Forskjell (meter)", y = "Tetthet") +
  theme_minimal()

# Forbered presisjon data
precision_data <- golf_data %>%
  rename_with(~ gsub("\\s*\\(|\\)", "", .x)) %>%
  rename_with(~ gsub("\\s+", "_", .x)) %>%
  filter(!is.na(Side))

ea_side <- precision_data %>% filter(Player == "EA") %>% pull(Side)
js_side <- precision_data %>% filter(Player == "JS") %>% pull(Side)

# JAGS model for precision comparison
model_string_2 <- "
model {
  # Likelihood - absolute deviation from center
  for (i in 1:n_ea) {
    y_ea[i] ~ dnorm(0, tau_ea)
  }
  for (j in 1:n_js) {
    y_js[j] ~ dnorm(0, tau_js)
  }
  
  # Priors
  tau_ea ~ dgamma(0.01, 0.01)
  tau_js ~ dgamma(0.01, 0.01)
  
  # Derived quantities
  sigma_ea <- 1 / sqrt(tau_ea)
  sigma_js <- 1 / sqrt(tau_js)
  
  # Better precision = smaller sigma
  more_precise <- ifelse(sigma_ea < sigma_js, 1, 0)
  diff_precision <- sigma_js - sigma_ea
}
"

data_jags_2 <- list(
  y_ea = ea_side,
  y_js = js_side,
  n_ea = length(ea_side),
  n_js = length(js_side)
)

params_2 <- c("sigma_ea", "sigma_js", "diff_precision")

model_2 <- jags.model(textConnection(model_string_2), 
                      data = data_jags_2, 
                      n.chains = 4, 
                      quiet = TRUE)

update(model_2, 5000)

samples_2 <- coda.samples(model_2, 
                          variable.names = params_2, 
                          n.iter = 10000)

summary(samples_2)

samples_df_2 <- as.data.frame(as.matrix(samples_2))

# Probability EA is more precise (smaller sigma)
prob_ea_precise <- mean(samples_df_2$sigma_ea < samples_df_2$sigma_js)
cat("\nProbability EA is more precise:", round(prob_ea_precise * 100, 2), "%\n")

ggplot(samples_df_2, aes(x = diff_precision)) +
  geom_density(fill = "lightgreen", alpha = 0.6) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Posterior: Forskjell i presisjon (σ_JS - σ_EA)",
       x = "Forskjell i standardavvik (meter)", 
       y = "Tetthet",
       subtitle = "Positiv = EA mer presis") +
  theme_minimal()

# Variasjon per kølle for hver spiller
variance_by_club <- carry_data %>%
  group_by(Player, Club) %>%
  summarise(
    n = n(),
    mean_carry = mean(Carry_m, na.rm = TRUE),
    sd_carry = sd(Carry_m, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n >= 5)  # Kun køller med minst 5 slag

# JAGS model for comparing variance by club
model_string_3 <- "
model {
  # Likelihood for each club
  for (i in 1:n_ea) {
    y_ea[i] ~ dnorm(mu_ea_club, tau_ea_club)
  }
  for (j in 1:n_js) {
    y_js[j] ~ dnorm(mu_js_club, tau_js_club)
  }
  
  # Priors
  mu_ea_club ~ dnorm(150, 0.001)
  mu_js_club ~ dnorm(150, 0.001)
  tau_ea_club ~ dgamma(0.01, 0.01)
  tau_js_club ~ dgamma(0.01, 0.01)
  
  # Derived
  sigma_ea_club <- 1 / sqrt(tau_ea_club)
  sigma_js_club <- 1 / sqrt(tau_js_club)
  cv_ea <- sigma_ea_club / mu_ea_club  # Coefficient of variation
  cv_js <- sigma_js_club / mu_js_club
}
"

# Run for each club type
consistency_results <- list()

for (club_name in unique(carry_data$Club)) {
  
  club_subset <- carry_data %>% filter(Club == club_name)
  ea_club <- club_subset %>% filter(Player == "EA") %>% pull(Carry_m)
  js_club <- club_subset %>% filter(Player == "JS") %>% pull(Carry_m)
  
  if (length(ea_club) < 5 | length(js_club) < 5) next
  
  data_jags_3 <- list(
    y_ea = ea_club,
    y_js = js_club,
    n_ea = length(ea_club),
    n_js = length(js_club)
  )
  
  model_3 <- jags.model(textConnection(model_string_3), 
                        data = data_jags_3, 
                        n.chains = 4, 
                        quiet = TRUE)
  
  update(model_3, 5000)
  
  samples_3 <- coda.samples(model_3, 
                            variable.names = c("sigma_ea_club", "sigma_js_club", "cv_ea", "cv_js"), 
                            n.iter = 10000)
  
  samples_df_3 <- as.data.frame(as.matrix(samples_3))
  
  consistency_results[[club_name]] <- data.frame(
    Club = club_name,
    EA_SD_mean = mean(samples_df_3$sigma_ea_club),
    JS_SD_mean = mean(samples_df_3$sigma_js_club),
    EA_CV_mean = mean(samples_df_3$cv_ea),
    JS_CV_mean = mean(samples_df_3$cv_js),
    Prob_EA_more_consistent = mean(samples_df_3$sigma_ea_club < samples_df_3$sigma_js_club)
  )
}

consistency_df <- bind_rows(consistency_results)
print(consistency_df)

# Visualization
ggplot(consistency_df, aes(x = reorder(Club, EA_SD_mean))) +
  geom_point(aes(y = EA_SD_mean, color = "EA"), size = 3) +
  geom_point(aes(y = JS_SD_mean, color = "JS"), size = 3) +
  coord_flip() +
  labs(title = "Konsistens per k0lle (standardavvik)",
       x = "Kolle", y = "Standardavvik (meter)",
       color = "Spiller") +
  theme_minimal()

# Forbered data med køllehastighet
speed_data <- golf_data %>%
  rename_with(~ gsub("\\s*\\(|\\)", "", .x)) %>%
  rename_with(~ gsub("\\s+", "_", .x)) %>%
  filter(!is.na(Carry_m) & !is.na(Club_Speed_ms))

# JAGS model for regression
model_string_4 <- "
model {
  # Likelihood
  for (i in 1:n) {
    y[i] ~ dnorm(mu[i], tau)
    mu[i] <- beta0 + beta1 * x[i] + beta2 * player[i] + beta3 * x[i] * player[i]
  }
  
  # Priors
  beta0 ~ dnorm(0, 0.001)      # Intercept
  beta1 ~ dnorm(0, 0.001)      # Effect of club speed
  beta2 ~ dnorm(0, 0.001)      # Player effect (EA = 1, JS = 0)
  beta3 ~ dnorm(0, 0.001)      # Interaction: does slope differ by player?
  tau ~ dgamma(0.01, 0.01)
  
  # Derived
  sigma <- 1 / sqrt(tau)
  
  # Slopes for each player
  slope_js <- beta1
  slope_ea <- beta1 + beta3
}
"

data_jags_4 <- list(
  y = speed_data$Carry_m,
  x = speed_data$Club_Speed_ms,
  player = ifelse(speed_data$Player == "EA", 1, 0),
  n = nrow(speed_data)
)

params_4 <- c("beta0", "beta1", "beta2", "beta3", "sigma", "slope_js", "slope_ea")

model_4 <- jags.model(textConnection(model_string_4), 
                      data = data_jags_4, 
                      n.chains = 4, 
                      quiet = TRUE)

update(model_4, 5000)

samples_4 <- coda.samples(model_4, 
                          variable.names = params_4, 
                          n.iter = 10000)

summary(samples_4)

samples_df_4 <- as.data.frame(as.matrix(samples_4))

cat("\nGjennomsnittlig effekt av 1 ms okning i kollehastighet:\n")
cat("JS:", round(mean(samples_df_4$slope_js), 2), "meter\n")
cat("EA:", round(mean(samples_df_4$slope_ea), 2), "meter\n")

# Visualization
ggplot(speed_data, aes(x = Club_Speed_ms, y = Carry_m, color = Player)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Sammenheng: Kollehastighet vs Slaglengde",
       x = "Kollehastighet (ms)", y = "Carry (meter)") +
  theme_minimal()

# Forbered data
precision_length_data <- golf_data %>%
  rename_with(~ gsub("\\s*\\(|\\)", "", .x)) %>%
  rename_with(~ gsub("\\s+", "_", .x)) %>%
  filter(!is.na(Carry_m) & !is.na(Side)) %>%
  mutate(abs_side = abs(Side))  # Absolutt sideavvik

# JAGS model
model_string_5 <- "
model {
  # Likelihood
  for (i in 1:n) {
    y[i] ~ dnorm(mu[i], tau)
    mu[i] <- beta0 + beta1 * x[i] + beta2 * player[i]
  }
  
  # Priors
  beta0 ~ dnorm(0, 0.001)
  beta1 ~ dnorm(0, 0.001)  # Effect of carry distance on precision
  beta2 ~ dnorm(0, 0.001)  # Player effect
  tau ~ dgamma(0.01, 0.01)
  
  # Derived
  sigma <- 1 / sqrt(tau)
}
"

data_jags_5 <- list(
  y = precision_length_data$abs_side,
  x = precision_length_data$Carry_m,
  player = ifelse(precision_length_data$Player == "EA", 1, 0),
  n = nrow(precision_length_data)
)

params_5 <- c("beta0", "beta1", "beta2", "sigma")

model_5 <- jags.model(textConnection(model_string_5), 
                      data = data_jags_5, 
                      n.chains = 4, 
                      quiet = TRUE)

update(model_5, 5000)

samples_5 <- coda.samples(model_5, 
                          variable.names = params_5, 
                          n.iter = 10000)

summary(samples_5)

samples_df_5 <- as.data.frame(as.matrix(samples_5))

# Is there a trade-off?
prob_tradeoff <- mean(samples_df_5$beta1 > 0)
cat("\nSannsynlighet for trade-off (lengre slag = mindre presisjon):", 
    round(prob_tradeoff * 100, 2), "%\n")

# Visualization
ggplot(precision_length_data, aes(x = Carry_m, y = abs_side, color = Player)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Sammenheng: Slaglengde vs Presisjon",
       x = "Carry (meter)", y = "Absolutt sideavvik (meter)") +
  theme_minimal()

# Hypotesetest: μ_EA > μ_JS for carry distance
# (Already done in Analysis 1, but let's formalize it)

# Reuse samples from Analysis 1
samples_df_1 <- as.data.frame(as.matrix(samples_1))

# Hypothesis 1: EA carries further than JS
h1_prob <- mean(samples_df_1$diff_means > 0)
h1_bf <- h1_prob / (1 - h1_prob)  # Bayes Factor approximation

cat("=== HYPOTESETEST 1: EA slar lengre enn JS ===\n")
cat("P(μ_EA > μ_JS | data) =", round(h1_prob * 100, 2), "%\n")
cat("Bayes Factor (approx) =", round(h1_bf, 2), "\n")
if (h1_prob > 0.95) cat("Konklusjon: Sterke bevis for at EA slår lengre\n")
if (h1_prob < 0.05) cat("Konklusjon: Sterke bevis for at JS slår lengre\n")
if (h1_prob >= 0.05 & h1_prob <= 0.95) cat("Konklusjon: Svake eller ingen bevis for forskjell\n")

# Hypothesis 2: EA is more precise than JS
samples_df_2 <- as.data.frame(as.matrix(samples_2))
h2_prob <- mean(samples_df_2$sigma_ea < samples_df_2$sigma_js)

cat("\n=== HYPOTESETEST 2: EA er mer presis enn JS ===\n")
cat("P(σ_EA < σ_JS | data) =", round(h2_prob * 100, 2), "%\n")
if (h2_prob > 0.95) cat("Konklusjon: Sterke bevis for at EA er mer presis\n")
if (h2_prob < 0.05) cat("Konklusjon: Sterke bevis for at JS er mer presis\n")

# Hypothesis 3: Significant effect of club speed
samples_df_4 <- as.data.frame(as.matrix(samples_4))
h3_prob <- mean(samples_df_4$beta1 > 0)

cat("\n=== HYPOTESETEST 3: Køllehastighet påvirker lengde ===\n")
cat("P(β₁ > 0 | data) =", round(h3_prob * 100, 2), "%\n")
if (h3_prob > 0.95) cat("Konklusjon: Sterke bevis for positiv effekt\n")

# Prediktiv fordeling for neste slag fra EA med Driver

# Filter data
driver_ea <- carry_data %>% 
  filter(Player == "EA" & Club == "Driver") %>%
  pull(Carry_m)

# JAGS model with predictive
model_string_7 <- "
model {
  # Likelihood for observed data
  for (i in 1:n) {
    y[i] ~ dnorm(mu, tau)
  }
  
  # Priors
  mu ~ dnorm(150, 0.001)
  tau ~ dgamma(0.01, 0.01)
  
  # Derived
  sigma <- 1 / sqrt(tau)
  
  # Predictive distribution for next shot
  y_pred ~ dnorm(mu, tau)
}
"

data_jags_7 <- list(
  y = driver_ea,
  n = length(driver_ea)
)

params_7 <- c("mu", "sigma", "y_pred")

model_7 <- jags.model(textConnection(model_string_7), 
                      data = data_jags_7, 
                      n.chains = 4, 
                      quiet = TRUE)

update(model_7, 5000)

samples_7 <- coda.samples(model_7, 
                          variable.names = params_7, 
                          n.iter = 10000)

samples_df_7 <- as.data.frame(as.matrix(samples_7))

cat("=== PREDIKTIV ANALYSE: Neste EA Driver-slag ===\n")
cat("Forventet verdi:", round(mean(samples_df_7$y_pred), 2), "meter\n")
cat("95% prediktivt intervall: [", 
    round(quantile(samples_df_7$y_pred, 0.025), 2), ",",
    round(quantile(samples_df_7$y_pred, 0.975), 2), "] meter\n")

# Visualization
ggplot(samples_df_7, aes(x = y_pred)) +
  geom_density(fill = "orange", alpha = 0.6) +
  geom_vline(xintercept = mean(samples_df_7$y_pred), 
             linetype = "dashed", color = "blue", size = 1) +
  labs(title = "Prediktiv fordeling: Neste EA Driver-slag",
       x = "Forventet carry (meter)", y = "Tetthet") +
  theme_minimal()

# Extract credible intervals from all analyses

cat("=== 95% KREDIBLE INTERVALLER ===\n\n")

# From Analysis 1: Mean carry distance
cat("1. GJENNOMSNITTLIG CARRY:\n")
cat("EA: [", 
    round(quantile(samples_df_1$mu_ea, 0.025), 2), ",",
    round(quantile(samples_df_1$mu_ea, 0.975), 2), "] meter\n")
cat("JS: [", 
    round(quantile(samples_df_1$mu_js, 0.025), 2), ",",
    round(quantile(samples_df_1$mu_js, 0.975), 2), "] meter\n")
cat("Forskjell (EA - JS): [", 
    round(quantile(samples_df_1$diff_means, 0.025), 2), ",",
    round(quantile(samples_df_1$diff_means, 0.975), 2), "] meter\n\n")

# From Analysis 2: Precision
cat("2. PRESISJON (standardavvik i sideavvik):\n")
cat("EA: [", 
    round(quantile(samples_df_2$sigma_ea, 0.025), 2), ",",
    round(quantile(samples_df_2$sigma_ea, 0.975), 2), "] meter\n")
cat("JS: [", 
    round(quantile(samples_df_2$sigma_js, 0.025), 2), ",",
    round(quantile(samples_df_2$sigma_js, 0.975), 2), "] meter\n\n")

# From Analysis 4: Club speed effect
cat("3. EFFEKT AV KØLLEHASTIGHET:\n")
cat("JS stigning: [", 
    round(quantile(samples_df_4$slope_js, 0.025), 2), ",",
    round(quantile(samples_df_4$slope_js, 0.975), 2), "] meter/mph\n")
cat("EA stigning: [", 
    round(quantile(samples_df_4$slope_ea, 0.025), 2), ",",
    round(quantile(samples_df_4$slope_ea, 0.975), 2), "] meter/mph\n\n")

# Visualization of all CIs
ci_data <- data.frame(
  Parameter = c("μ_EA", "μ_JS", "Δμ", "σ_EA (presisjon)", 
                "σ_JS (presisjon)", "β₁ (hastighet)"),
  Mean = c(
    mean(samples_df_1$mu_ea),
    mean(samples_df_1$mu_js),
    mean(samples_df_1$diff_means),
    mean(samples_df_2$sigma_ea),
    mean(samples_df_2$sigma_js),
    mean(samples_df_4$beta1)
  ),
  Lower = c(
    quantile(samples_df_1$mu_ea, 0.025),
    quantile(samples_df_1$mu_js, 0.025),
    quantile(samples_df_1$diff_means, 0.025),
    quantile(samples_df_2$sigma_ea, 0.025),
    quantile(samples_df_2$sigma_js, 0.025),
    quantile(samples_df_4$beta1, 0.025)
  ),
  Upper = c(
    quantile(samples_df_1$mu_ea, 0.975),
    quantile(samples_df_1$mu_js, 0.975),
    quantile(samples_df_1$diff_means, 0.975),
    quantile(samples_df_2$sigma_ea, 0.975),
    quantile(samples_df_2$sigma_js, 0.975),
    quantile(samples_df_4$beta1, 0.975)
  )
)

ggplot(ci_data, aes(x = Parameter, y = Mean)) +
  geom_point(size = 3, color = "blue") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  coord_flip() +
  labs(title = "95% Kredible Intervaller",
       x = "", y = "Estimert verdi") +
  theme_minimal()

library(rjags)
library(coda)
library(ggplot2)
library(gridExtra)

# =======================
# ANALYSE 9: EFFEKT AV TRENING PÅ SLAGLENGDE
# =======================

# Data
weeks <- c(0, 4, 8, 12, 16, 20)
carry_distance <- c(245, 248, 252, 258, 262, 265)

# JAGS modell
model_string <- "
model {
  # Likelihood
  for (i in 1:N) {
    y[i] ~ dnorm(mu[i], tau)
    mu[i] <- beta0 + beta1 * x[i]
  }
  
  # Priors
  beta0 ~ dnorm(240, 0.0001)  # Intercept
  beta1 ~ dnorm(0, 0.01)      # Slope (effekt per uke)
  tau ~ dgamma(0.001, 0.001)  # Precision
  sigma <- 1 / sqrt(tau)      # Standard deviation
  
  # Prediksjoner for fremtidige uker
  for (j in 1:N_pred) {
    mu_pred[j] <- beta0 + beta1 * x_pred[j]
    y_pred[j] ~ dnorm(mu_pred[j], tau)
  }
}
"

# Forbered data
jags_data <- list(
  y = carry_distance,
  x = weeks,
  N = length(weeks),
  x_pred = c(24, 28, 32, 36, 40),  # Fremtidige uker
  N_pred = 5
)

# Kjør JAGS
jags_model <- jags.model(
  textConnection(model_string),
  data = jags_data,
  n.chains = 3,
  n.adapt = 1000
)

update(jags_model, 1000)  # Burn-in

samples <- coda.samples(
  jags_model,
  variable.names = c("beta0", "beta1", "sigma", "mu_pred", "y_pred"),
  n.iter = 5000
)

# Konverter til dataframe
samples_df <- as.data.frame(as.matrix(samples))

# =======================
# VISUALISERING
# =======================

# Plot 1: Posterior for beta1 (effekt per uke)
p1 <- ggplot(samples_df, aes(x = beta1)) +
  geom_histogram(bins = 50, fill = "steelblue", alpha = 0.7) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "red", linewidth = 1) +
  labs(
    title = "Posterior fordeling: Effekt per uke (beta1)",
    x = "Økning i carry distance per uke (yards)",
    y = "Frekvens"
  ) +
  theme_minimal(base_size = 12)

# Plot 2: Posterior for sigma (usikkerhet)
p2 <- ggplot(samples_df, aes(x = sigma)) +
  geom_histogram(bins = 50, fill = "darkgreen", alpha = 0.7) +
  labs(
    title = "Posterior fordeling: Standardavvik (sigma)",
    x = "Sigma (yards)",
    y = "Frekvens"
  ) +
  theme_minimal(base_size = 12)

# Plot 3: Observerte data + regresjonslinjer
regression_samples <- samples_df[sample(nrow(samples_df), 200), ]

p3 <- ggplot() +
  # Regresjonslinjer fra posterior
  geom_abline(
    data = regression_samples,
    aes(intercept = beta0, slope = beta1),
    alpha = 0.1,
    color = "steelblue"
  ) +
  # Observerte datapunkter
  geom_point(
    data = data.frame(weeks = weeks, carry = carry_distance),
    aes(x = weeks, y = carry),
    size = 3,
    color = "red"
  ) +
  labs(
    title = "Lineær regresjon med usikkerhet",
    x = "Uker med trening",
    y = "Carry distance (yards)"
  ) +
  theme_minimal(base_size = 12)

# Kombiner plottene
grid.arrange(p1, p2, p3, ncol = 2)

# =======================
# RESULTATER
# =======================

cat("\n=== ANALYSE 9: EFFEKT AV TRENING ===\n\n")

# Effekt per uke (beta1)
beta1_mean <- mean(samples_df$beta1)
beta1_ci <- quantile(samples_df$beta1, c(0.025, 0.975))

cat("Gjennomsnittlig økning per uke:\n")
cat(sprintf("  %.2f yards/uke (95%% CI: %.2f - %.2f)\n\n", 
            beta1_mean, beta1_ci[1], beta1_ci[2]))

# Sannsynlighet for positiv effekt
prob_positive <- mean(samples_df$beta1 > 0)
cat(sprintf("Sannsynlighet for positiv effekt: %.1f%%\n\n", prob_positive * 100))

# Prediksjoner for fremtidige uker
cat("Prediksjoner for fremtidige uker:\n")
for (i in 1:5) {
  week <- jags_data$x_pred[i]
  col_name_mu <- paste0("mu_pred[", i, "]")
  col_name_y <- paste0("y_pred[", i, "]")
  
  mu_mean <- mean(samples_df[[col_name_mu]])
  mu_ci <- quantile(samples_df[[col_name_mu]], c(0.025, 0.975))
  
  y_mean <- mean(samples_df[[col_name_y]])
  y_ci <- quantile(samples_df[[col_name_y]], c(0.025, 0.975))
  
  cat(sprintf("  Uke %d: Forventet = %.1f yards (95%% CI: %.1f - %.1f)\n",
              week, mu_mean, mu_ci[1], mu_ci[2]))
  cat(sprintf("          Prediksjonsintervall: %.1f - %.1f yards\n\n",
              y_ci[1], y_ci[2]))
}
# Lagre plottene som PNG-filer
ggsave("analyse9_plot1_effekt_per_uke.png", plot = p1, width = 10, height = 6, dpi = 300)
ggsave("analyse9_plot2_sigma.png", plot = p2, width = 10, height = 6, dpi = 300)
ggsave("analyse9_plot3_regresjon.png", plot = p3, width = 10, height = 6, dpi = 300)

cat("\n✓ Plottene er lagret som PNG-filer i:\n")
cat("  ", getwd(), "\n\n")
cat("Filer:\n")
cat("  - analyse9_plot1_effekt_per_uke.png\n")
cat("  - analyse9_plot2_sigma.png\n")
cat("  - analyse9_plot3_regresjon.png\n")

