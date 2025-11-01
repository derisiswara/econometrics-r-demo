# ============================================================================
# ANALISIS EKONOMETRIK: DETERMINAN GDP PER CAPITA
# Contoh Lengkap dengan Regresi OLS dan Panel Data
# ============================================================================

# Install dan Load Packages
# install.packages(c("plm", "lmtest", "sandwich", "stargazer", 
#                    "ggplot2", "dplyr", "tidyr", "corrplot", "car", "readxl"))

library(plm)            # Panel data regression
library(lmtest)         # Diagnostic tests
library(sandwich)       # Robust standard errors
library(stargazer)      # Publication-quality tables
library(ggplot2)        # Visualization
library(dplyr)          # Data manipulation
library(tidyr)          # Data reshaping
library(corrplot)       # Correlation plot
library(car)            # VIF test
library(readxl)        # Read Excel files

# Set working directory (sesuaikan dengan folder Anda)
setwd("C:\\Users\\derik\\Downloads\\slides_demo_r")
getwd()

# ============================================================================
# 1. DATA PREPARATION
# ============================================================================

# Load data
df <- read_xlsx("gdp_data.xlsx")
head(df)

#- `country`: Nama negara
#- `continent`: Benua
#- `year`: Tahun (1952-2007)
#- `lifeExp`: Harapan hidup (tahun)
#- `pop`: Populasi
#- `gdpPercap`: GDP per capita (US$)

# Lihat struktur data
str(df)

# Buat variabel tambahan untuk analisis yang lebih menarik
df <- df %>%
  mutate(
    log_gdpPercap = log(gdpPercap),          # Log GDP per capita
    log_pop = log(pop),                       # Log population
    lifeExp_sq = lifeExp^2,                   # Life expectancy squared
    continent_factor = as.factor(continent),  # Continent as factor
    year_factor = as.factor(year)             # Year as factor
  )

# Subset data untuk cross-section analysis (tahun 2007 saja)
df_2007 <- df %>% filter(year == 2007)

# ============================================================================
# 2. DESCRIPTIVE STATISTICS
# ============================================================================

cat("\n=== DESCRIPTIVE STATISTICS ===\n")

# Summary statistics untuk variabel utama
summary_vars <- df_2007 %>%
  select(gdpPercap, lifeExp, pop) %>%
  summary()
print(summary_vars)

#install.packages("psych")
library(psych)
df_2007 %>%
  select(gdpPercap, lifeExp, pop) %>%
  describe()

# Descriptive by continent
desc_by_continent <- df_2007 %>%
  group_by(continent) %>%
  summarise(
    N = n(),
    Mean_GDP = mean(gdpPercap),
    SD_GDP = sd(gdpPercap),
    Mean_LifeExp = mean(lifeExp),
    SD_LifeExp = sd(lifeExp)
  )
print(desc_by_continent)

# ============================================================================
# 3. DATA VISUALIZATION
# ============================================================================

cat("\n=== DATA VISUALIZATION ===\n")

# Plot 1: Scatter plot GDP vs Life Expectancy
p1 <- ggplot(df_2007, aes(x = lifeExp, y = gdpPercap, color = continent)) +
  geom_point(alpha = 0.7, size = 3) +
  scale_y_log10() +
  labs(title = "GDP per Capita vs Life Expectancy (2007)",
       x = "Life Expectancy (years)",
       y = "GDP per Capita (log scale)",
       color = "Continent") +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p1)
ggsave("plot1_scatter_gdp_life.png", p1, width = 10, height = 6)

# Plot 2: Time trend by continent
p2 <- df %>%
  group_by(year, continent) %>%
  summarise(mean_gdp = mean(gdpPercap), .groups = 'drop') %>%
  ggplot(aes(x = year, y = mean_gdp, color = continent, group = continent)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(title = "Average GDP per Capita Over Time by Continent",
       x = "Year",
       y = "Average GDP per Capita",
       color = "Continent") +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p2)
ggsave("plot2_trend_continent.png", p2, width = 10, height = 6)

# Plot 3: Distribution of log GDP
p3 <- ggplot(df_2007, aes(x = log_gdpPercap)) +
  geom_histogram(aes(y = ..density..), bins = 30, fill = "steelblue", alpha = 0.7) +
  geom_density(color = "red", size = 1) +
  labs(title = "Distribution of Log GDP per Capita (2007)",
       x = "Log GDP per Capita",
       y = "Density") +
  theme_minimal()
print(p3)
ggsave("plot3_distribution.png", p3, width = 10, height = 6)

# ============================================================================
# 4. CORRELATION ANALYSIS
# ============================================================================

cat("\n=== CORRELATION MATRIX ===\n")

# Correlation matrix
cor_vars <- df_2007 %>%
  select(log_gdpPercap, lifeExp, log_pop)

cor_matrix <- cor(cor_vars, use = "complete.obs")
print(round(cor_matrix, 3))

# Correlation plot
png("plot4_correlation.png", width = 800, height = 800)
corrplot(cor_matrix, method = "color", type = "upper", 
         addCoef.col = "black", number.cex = 1.2,
         tl.col = "black", tl.srt = 45,
         title = "Correlation Matrix", mar = c(0,0,1,0))
dev.off()

# ============================================================================
# 5. CROSS-SECTIONAL REGRESSION (OLS) - DATA 2007
# ============================================================================

cat("\n=== CROSS-SECTIONAL OLS REGRESSION ===\n")

# Model 1: Simple regression
model1_ols <- lm(log_gdpPercap ~ lifeExp, data = df_2007)

# Model 2: Multiple regression
model2_ols <- lm(log_gdpPercap ~ lifeExp + log_pop, data = df_2007)

# Model 3: With quadratic term
model3_ols <- lm(log_gdpPercap ~ lifeExp + lifeExp_sq + log_pop, data = df_2007)

# Model 4: With continent fixed effects
model4_ols <- lm(log_gdpPercap ~ lifeExp + log_pop + continent_factor, data = df_2007)

# Display results
summary(model1_ols)
summary(model2_ols)
summary(model3_ols)
summary(model4_ols)

# Stargazer output (publication-quality table)
stargazer(model1_ols, model2_ols, model3_ols, model4_ols,
          type = "text",
          title = "OLS Regression Results: Determinants of GDP per Capita (2007)",
          dep.var.labels = "Log GDP per Capita",
          covariate.labels = c("Life Expectancy", "Life Exp Squared", 
                               "Log Population", "Americas", "Asia", 
                               "Europe", "Oceania"),
          omit.stat = c("f", "ser"),
          digits = 3)

# ============================================================================
# 6. DIAGNOSTIC TESTS FOR OLS
# ============================================================================

cat("\n=== DIAGNOSTIC TESTS (MODEL 4) ===\n")

# Test for heteroskedasticity (Breusch-Pagan test)
bp_test <- bptest(model4_ols)
cat("\nBreusch-Pagan Test for Heteroskedasticity:\n")
print(bp_test)

# Test for autocorrelation (Durbin-Watson test)
dw_test <- dwtest(model4_ols)
print(dw_test)

# Test for autocorrelation (Breusch-Godfrey test)
bg_test <- bgtest(model4_ols, order = 1)
cat("\nBreusch-Godfrey Test for Autocorrelation:\n")
print(bg_test)

# Test for normality of residuals (Shapiro-Wilk)
shapiro_test <- shapiro.test(residuals(model4_ols))
cat("\nShapiro-Wilk Test for Normality:\n")
print(shapiro_test)

# Test for multicollinearity (VIF)
vif_values <- vif(model4_ols)
cat("\nVariance Inflation Factors (VIF):\n")
print(vif_values)

# Robust standard errors (heteroskedasticity-consistent)
robust_se <- coeftest(model4_ols, vcov = vcovHC(model4_ols, type = "HC1"))
cat("\nRobust Standard Errors:\n")
print(robust_se)

# Plot diagnostics
png("plot5_diagnostic.png", width = 1200, height = 900)
par(mfrow = c(2, 2))
plot(model4_ols)
dev.off()

# ============================================================================
# 7. PANEL DATA REGRESSION
# ============================================================================

cat("\n=== PANEL DATA REGRESSION ===\n")

# Declare panel data structure
pdata <- pdata.frame(df, index = c("country", "year"))

# Check if it's balanced
cat("\nIs the panel balanced?", is.pbalanced(pdata), "\n")

# Model 1: Pooled OLS
model1_panel_pooled <- plm(log_gdpPercap ~ lifeExp + log_pop,
                           data = pdata,
                           model = "pooling")

# Model 2: Fixed Effects (within)
model2_panel_fe <- plm(log_gdpPercap ~ lifeExp + log_pop,
                       data = pdata,
                       model = "within",
                       effect = "individual")

# Model 3: Random Effects
model3_panel_re <- plm(log_gdpPercap ~ lifeExp + log_pop,
                       data = pdata,
                       model = "random",
                       effect = "individual")

# Model 4: Two-way Fixed Effects (country + time)
model4_panel_twoway <- plm(log_gdpPercap ~ lifeExp + log_pop,
                           data = pdata,
                           model = "within",
                           effect = "twoways")

# Display results
summary(model1_panel_pooled)
summary(model2_panel_fe)
summary(model3_panel_re)
summary(model4_panel_twoway)

# Stargazer output for panel models
stargazer(model1_panel_pooled, model2_panel_fe, model3_panel_re, model4_panel_twoway,
          type = "text",
          title = "Panel Data Regression Results",
          column.labels = c("Pooled OLS", "Fixed Effects", "Random Effects", "Two-way FE"),
          dep.var.labels = "Log GDP per Capita",
          covariate.labels = c("Life Expectancy", "Log Population"),
          omit.stat = c("f", "ser"),
          digits = 3)

# Save to file
stargazer(model1_panel_pooled, model2_panel_fe, model3_panel_re, model4_panel_twoway,
          type = "html",
          out = "table2_panel_results.html",
          title = "Panel Data Regression Results",
          column.labels = c("Pooled OLS", "FE", "RE", "Two-way FE"),
          digits = 3)

# ============================================================================
# 8. PANEL DATA DIAGNOSTIC TESTS
# ============================================================================

cat("\n=== PANEL DATA DIAGNOSTIC TESTS ===\n")

# F test: Pooled OLS vs Fixed Effects
f_test <- pFtest(model2_panel_fe, model1_panel_pooled)
cat("\nF Test (Pooled OLS vs Fixed Effects):\n")
print(f_test)

# Hausman Test: Fixed Effects vs Random Effects
hausman_test <- phtest(model2_panel_fe, model3_panel_re)
cat("\nHausman Test (Fixed Effects vs Random Effects):\n")
print(hausman_test)

# Breusch-Pagan LM test: Pooled OLS vs Random Effects
bp_lm_test <- plmtest(model1_panel_pooled, type = "bp")
cat("\nBreusch-Pagan LM Test (Pooled OLS vs Random Effects):\n")
print(bp_lm_test)

# Test for serial correlation
serial_test <- pbgtest(model2_panel_fe)
cat("\nBreusch-Godfrey Test for Serial Correlation:\n")
print(serial_test)

# Test for cross-sectional dependence
cd_test <- pcdtest(model2_panel_fe, test = "lm")
cat("\nCross-Sectional Dependence Test:\n")
print(cd_test)

# Test for heteroskedasticity
het_test <- bptest(model2_panel_fe)
cat("\nBreusch-Pagan Test for Heteroskedasticity:\n")
print(het_test)


# ============================================================================
# 9. ROBUST STANDARD ERRORS FOR PANEL
# ============================================================================

cat("\n=== ROBUST STANDARD ERRORS (PANEL FE) ===\n")

# Cluster-robust standard errors (clustered by country)
robust_panel <- coeftest(model2_panel_fe, 
                         vcov = vcovHC(model2_panel_fe, 
                                       type = "HC1", 
                                       cluster = "group"))
print(robust_panel)

# ============================================================================
# 10. ROBUSTNESS CHECKS
# ============================================================================

cat("\n=== ROBUSTNESS CHECKS ===\n")

# Robustness 1: Exclude influential observations
# Find countries with extreme GDP
extreme_countries <- df_2007 %>%
  filter(gdpPercap > quantile(gdpPercap, 0.95) | 
           gdpPercap < quantile(gdpPercap, 0.05)) %>%
  select(country, gdpPercap)

cat("\nExtreme GDP countries (top and bottom 5%):\n")
print(extreme_countries)

df_robust <- df %>%
  filter(!(country %in% extreme_countries$country))

pdata_robust <- pdata.frame(df_robust, index = c("country", "year"))

model_robust <- plm(log_gdpPercap ~ lifeExp + log_pop,
                    data = pdata_robust,
                    model = "within",
                    effect = "individual")

cat("\nFE Model without extreme observations:\n")
summary(model_robust)

# Robustness 2: Different time period
df_recent <- df %>% filter(year >= 1997)
pdata_recent <- pdata.frame(df_recent, index = c("country", "year"))

model_recent <- plm(log_gdpPercap ~ lifeExp + log_pop,
                    data = pdata_recent,
                    model = "within",
                    effect = "individual")

cat("\nFE Model for recent period (1997-2007):\n")
summary(model_recent)

# ============================================================================
# 11. HETEROGENEITY ANALYSIS
# ============================================================================

cat("\n=== HETEROGENEITY ANALYSIS BY CONTINENT ===\n")

# Run FE regression by continent
continents <- unique(df$continent)

heterogeneity_results <- list()

for (cont in continents) {
  df_cont <- df %>% filter(continent == cont)
  
  # Check if there's enough variation
  if (length(unique(df_cont$country)) > 5) {
    pdata_cont <- pdata.frame(df_cont, index = c("country", "year"))
    
    model_cont <- tryCatch({
      plm(log_gdpPercap ~ lifeExp + log_pop,
          data = pdata_cont,
          model = "within",
          effect = "individual")
    }, error = function(e) NULL)
    
    if (!is.null(model_cont)) {
      heterogeneity_results[[cont]] <- model_cont
      cat("\n", cont, ":\n", sep = "")
      print(summary(model_cont))
    }
  }
}

# Dynamic Panel Data

# ============================================================================
# ARELLANO-BOND DIFFERENCE GMM
# ============================================================================

cat("\n=== ARELLANO-BOND DIFFERENCE GMM ===\n")

df_gmm <- df |>
  dplyr::select(country, year, log_gdpPercap, lifeExp, log_pop) |>
  dplyr::filter(dplyr::if_all(dplyr::everything(), ~ !is.na(.)))

pdata <- pdata.frame(df_gmm, index = c("country", "year"))

# Arellano-Bond (Difference GMM)
# Uses lags t-2 and earlier as instruments for differenced equation
model_ab <- pgmm(
  log_gdpPercap ~ lag(log_gdpPercap, 1) + lifeExp + log_pop | 
    lag(log_gdpPercap, 2:99) + lag(lifeExp, 2:99) + lag(log_pop, 2:99),
  data = pdata,
  effect = "individual",
  model = "onestep",
  transformation = "ld"
)

cat("\nArellano-Bond Difference GMM Results:\n")
summary(model_ab)

# Two-step estimation (more efficient) - varian (standard error)-nya lebih kecil
model_ab_twostep <- pgmm(
  log_gdpPercap ~ lag(log_gdpPercap, 1) + lifeExp + log_pop | 
    lag(log_gdpPercap, 2:99) + lag(lifeExp, 2:99) + lag(log_pop, 2:99),
  data = pdata,
  effect = "individual",
  model = "twosteps",
  transformation = "ld"
)

cat("\nArellano-Bond Two-Step GMM:\n")
summary(model_ab_twostep)

# ============================================================================
# BLUNDELL-BOND SYSTEM GMM
# ============================================================================

cat("\n=== BLUNDELL-BOND SYSTEM GMM ===\n")

# System GMM (combines difference and levels equations)
# Generally preferred - more efficient and addresses weak instruments
model_sys <- pgmm(
  log_gdpPercap ~ lag(log_gdpPercap, 1) + lifeExp + log_pop | 
    lag(log_gdpPercap, 2:99) + lag(lifeExp, 2:99) + lag(log_pop, 2:99),
  data = pdata,
  effect = "individual",
  model = "onestep",
  transformation = "ld"
)

cat("\nSystem GMM One-Step Results:\n")
summary(model_sys)

# Two-step System GMM with robust (Windmeijer-corrected) standard errors
model_sys_twostep <- pgmm(
  log_gdpPercap ~ lag(log_gdpPercap, 1) + lifeExp + log_pop | 
    lag(log_gdpPercap, 2:99) + lag(lifeExp, 2:99) + lag(log_pop, 2:99),
  data = pdata,
  effect = "individual",
  model = "twosteps",
  transformation = "ld"
)

cat("\nSystem GMM Two-Step (Windmeijer-corrected SE):\n")
summary(model_sys_twostep)
