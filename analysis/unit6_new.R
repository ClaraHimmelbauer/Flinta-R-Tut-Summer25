# PREP ----------------------------------------------------
# clean workspace
rm(list = ls()); gc()

# ============================
# PARALLEL TOOLKIT FOR R
# ============================

library(future)
library(furrr)

options(parallelly.forked.run = TRUE)


# Detect OS
.is_windows <- grepl("windows", tolower(Sys.info()[["sysname"]]))
.is_linux   <- grepl("linux", tolower(Sys.info()[["sysname"]]))

# Function: Activate parallelization
parallel_on <- function(cores = parallel::detectCores()) {
  
  if (.is_linux) {
    plan(multicore, workers = cores)
    message("Parallelization activ: multicore (Linux/WSL2) with ", cores, " cores.")
  } else if (.is_windows) {
    plan(multisession, workers = cores)
    message("Parallelization activ: multisession (Windows) with ", cores, " cores.")
  } else {
    plan(multisession, workers = cores)
    message("Parallelization activ: multisession (unknown OS) with ", cores, " cores.")
  }
}

# Function: Disable parallelization
parallel_off <- function() {
  plan(sequential)
  message("Parallelization deactivated (sequential).")
}

# Function: Status anzeigen
parallel_status <- function() {
  cat("Current Parallel Plan:\n")
  print(plan())
}

# Default RNG-safe future_map wrapper (optional, but very useful)
future_map_safe <- function(.x, .f, ...) {
  future_map(.x, .f, ..., .options = furrr_options(seed = TRUE))
}

parallel_on()
parallel_status()
#parallel_off()



# packages
packages <- c("tidyverse", "lmtest", "haven", "ggridges", "broom", "boot", "survey", "spatstat", "convey")
# sapply(packages, install.packages, character.only = T)
sapply(packages, library, character.only = T)

# functions -----------------------------------------------

# cumulative density Functions
genCDF<-function(x,w) ewcdf(x=x,weights = w, normalise = FALSE)(x)/sum(w)
cutCDF<-function(x,w,q) cut(genCDF(x,w),breaks=seq(0,1,1/q),labels = as.character(1:q))

# DATA ----------------------------------------------------

silc <- readRDS("data/silc_2022.rds")
glimpse(silc)

# DATA WRANGLING ------------------------------------------

silc<- silc |>
  filter(age>=18, workinghours>0)

silc$employed <- factor(silc$employed,
                        levels = c(0,1),
                        labels = c("no", "yes"))

# vingtiles
silc <- silc |>
  filter(netinc>0) |>
  mutate(across(c(netinc, grossinc), 
                list("20" = ~cutCDF(., pweight, 20))))

silc$netinc_20 <- as.numeric(as.character(silc$netinc_20))


# WHAT VARIABLES DO WE PUT IN OUR REGRESSION? -------------

# 1. do it in a loop
# 2. distinguishing between categorical and numerical data

names <- c("degurba", "sex", "age", "activity", "birthplace",
           "employed", "workinghours", "educ")

# loop basics ---------------
for(i in 1:10){
  print(i^2)
}

for(single_name in names){
  print(single_name)
}

for(i in 1:length(names)){
  single_name <- names[i]
  print(single_name)
}

# if else basics ------------

x <- c(1,2,3)

#x <- c("yes", "nope")

if(is.numeric(x)){
  print("wohoo, numeric")
} else {
  print("nope, not numeric")
}

# so let's make our loop ----

i <- 5
i <- 3


silc$educ <- forcats::fct_relevel(
  silc$educ,
  "Compulsory schooling",
  "Apprenticeship / vocational training",
  "Technical or commercial school",
  "Upper secondary (Matura)",
  "University or higher education degree",
  "Other post-secondary degree"
)

color_sex <- c("Male" = "#CC6677", "Female" = "#4477AA")
color_default <- "skyblue2"
line_col <- "grey20"



for (v in names) {
  
  # Set current loop variable
  var <- v
  
  # Drop missing values for the target variable to ensure clean plotting
  plot_data <- silc %>%
    filter(!is.na(.data[[var]]))
  
  # Determine variable type for conditional plotting logic
  is_num <- is.numeric(plot_data[[var]])
  
  if (is_num) {
    
    # -------------------------------------------------------------------------
    # NUMERIC VARIABLES: SCATTERPLOT WITH TRENDLINE
    # -------------------------------------------------------------------------
    
    # Calculate Pearson correlation coefficient using pairwise complete observations
    cor_val <- cor(
      plot_data[[var]],
      plot_data$netinc_20,
      use = "complete.obs"
    )
    
    # Generate scatterplot with a generalized additive model (GAM) smooth line
    p <- ggplot(
      plot_data,
      aes(
        x = .data[[var]],
        y = netinc_20
      )
    ) +
      # Scale point sizes by sample survey weights (pweight)
      geom_point(
        aes(size = pweight),
        color = "grey40",
        alpha = 0.35
      ) +
      # Explicitly specify GAM method and formula to stabilize discrete numbers
      geom_smooth(
        method = "gam",
        formula = y ~ s(x, bs = "cs"),
        color = "#3366BB"
      ) +
      # Hide the size legend to keep the visualization clean
      scale_size_continuous(
        guide = "none"
      ) +
      # Dynamic academic labeling
      labs(
        title = paste0("Correlation: ", var, " vs Income"),
        subtitle = paste0("Pearson Correlation Coeff.: ", round(cor_val, 3)),
        x = var,
        y = "Income Vingtile"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(face = "bold")
      )
    
    print(p)
    
  } else {
    
    # -------------------------------------------------------------------------
    # CATEGORICAL VARIABLES: WEIGHTED VIOLIN & STANDARD BOXPLOT
    # -------------------------------------------------------------------------
    
    # Apply dynamic color scaling based on the factor variable type
    if (var == "sex") {
      fill_scale <- scale_fill_manual(
        values = color_sex,
        na.translate = FALSE
      )
    } else {
      # Determine the number of active factor levels after dropping empty ones
      n_levels <- length(levels(droplevels(plot_data[[var]])))
      
      fill_scale <- scale_fill_manual(
        values = rep(color_default, n_levels),
        na.translate = FALSE
      )
    }
    
    # Generate conditional distribution plot
    p <- ggplot(
      plot_data,
      aes(
        x = netinc_20,
        y = droplevels(.data[[var]]),
        fill = droplevels(.data[[var]])
      )
    ) +
      # Map survey weights strictly within geom_violin for density curves
      geom_violin(
        aes(weight = pweight),
        alpha = 0.35,
        color = NA,
        trim = FALSE
      ) +
      # Standard boxplot to showcase the distribution of your pre-weighted vingtiles
      geom_boxplot(
        width = 0.12,
        color = line_col,
        alpha = 0.95,
        outlier.color = line_col
      ) +
      fill_scale +
      labs(
        title = paste0("Weighted Distribution of Income by ", var),
        subtitle = "Weighted violin plot overlaid with boxplot (Vingtiles)",
        x = "Income Vingtile",
        y = var
      ) +
      theme_minimal(base_size = 14) +
      theme(
        legend.position = "none",
        plot.title = element_text(face = "bold")
      )
    
print(p)
  }
}

# --------------------------------------------------------------
# EXAMPLE 1: Numerical variable: "age"
# --------------------------------------------------------------

# 1. Create a clean dataset for age
plot_data_age <- silc %>%
  filter(!is.na(age))

# 2. Check if age is numeric
is.numeric(plot_data_age$age)
# TRUE

# 3. Calculate Pearson correlation coefficient
cor_age <- cor(
  plot_data_age$age,
  plot_data_age$netinc_20,
  use = "complete.obs"
)

# 4. Create plot identical to the loop style
p_age <- ggplot(
  plot_data_age,
  aes(
    x = age,
    y = netinc_20
  )
) +
  geom_point(
    aes(size = pweight),
    color = "grey40",
    alpha = 0.35
  ) +
  geom_smooth(
    method = "gam",
    formula = y ~ s(x, bs = "cs"),
    color = "#3366BB"
  ) +
  scale_size_continuous(
    guide = "none"
  ) +
  labs(
    title = "Correlation: age vs Income",
    subtitle = paste0("Pearson Correlation Coeff.: ", round(cor_age, 3)),
    x = "age",
    y = "Income Vingtile"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold")
  )

# 5. Show the plot
p_age

# DEFINE ADDITIONAL VARS ----------------------------------
# DATA WRANGLING #2 ---------------------------------------

silc$agesq <- silc$age^2
silc$agecu <- silc$age^3

silc$workinghours_sq <- silc$workinghours^2
silc$workinghours_cu <- silc$workinghours^3

silc$activity2 <- ifelse(silc$activity == "Employed", "Employed",
                         ifelse(silc$activity == "Retired", "Retired", "Other non-employed"))
silc$activity2 <- factor(silc$activity2)

# SURVEY DESIGN -------------------------------------------

silc$strata <- interaction(silc$state, silc$region, drop = TRUE)

# Individual-level survey design
silc.svy <- svydesign(
  ids = ~hid,           # Primary Sampling Unit (PSU) is the individual ID
  strata = ~strata,      # Stratification variable: 'region x state'
  weights = ~pweight,   # Use personal survey weights to ensure representation
  data = silc,       # Input dataset
  nest = TRUE
) %>% 
  convey_prep()      # Prepare for inequality analysis (e.g., Lorenz curve)

# MODEL ---------------------------------------------------
# recommended: start simple and add gradually

# start with simple model
ols <- lm(netinc_20 ~
            degurba +
            sex + 
            age + 
            activity + 
            birthplace + 
            workinghours + 
            educ,
          data = silc,
          weights = pweight)
summary(ols)

# add higher order terms
ols2 <- lm(netinc_20 ~
            degurba +
            sex + 
            age + agesq + 
            activity + 
            birthplace + 
            workinghours + workinghours_sq + workinghours_cu +
            educ,
          data = silc,
          weights = pweight)
summary(ols2)

# add different variable specifications
ols3 <- lm(netinc_20 ~
             degurba +
             sex + 
             age + agesq +
             activity2 +
             birthplace + 
             workinghours + workinghours_sq + workinghours_cu +
             educ,
           data = silc,
           weights = pweight)
summary(ols3)

# add interaction terms
ols4 <- lm(netinc_20 ~
             degurba +
             sex + 
             age + agesq + 
             activity + 
             birthplace + 
             workinghours + workinghours_sq + workinghours_cu +
             educ +
             degurba:birthplace +
             degurba:sex,
           data = silc,
           weights = pweight)
summary(ols4)


ols4_svy <- svyglm(
  netinc_20 ~
    degurba +
    sex + 
    age + agesq +
    activity +
    birthplace +
    workinghours + workinghours_sq + workinghours_cu +
    educ +
    degurba:birthplace +
    degurba:sex,
  design = silc.svy
)
summary(ols4_svy)

texreg::screenreg(list(ols4, ols4_svy))

# Tidy outputs
ols_tidy <- broom::tidy(ols4, conf.int = TRUE) %>% mutate(model = "OLS")
svy_tidy <- broom::tidy(ols4_svy, conf.int = TRUE) %>% mutate(model = "Survey")

# Combine
comp <- bind_rows(ols_tidy, svy_tidy)

# Plot Standard Errors
ggplot(comp, aes(x = term, y = std.error, fill = model)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(title = "Comparison of Standard Errors: OLS vs. Survey-OLS",
       x = "Coefficient",
       y = "Standard Error") +
  scale_fill_manual(values = c("black", "steelblue"))

# PRESENTING MODELS ---------------------------------------
# tables --------------------

# stargazer package
stargazer::stargazer(ols4, type = "latex")

# modelsummary package
modelsummary::modelsummary(ols)

# compare different models on screen
texreg::screenreg(list(ols, ols4))

# coefficient plot ----------
dfols <- broom::tidy(ols4, conf.int = T)

dfols$sig <- ifelse(dfols$p.value < 0.01, "1% level",
                    ifelse(dfols$p.value < 0.05, "5% level",
                           ifelse(dfols$p.value < 0.1, "10% level", "Higher")))

table(dfols$sig)

ggplot(data = dfols, aes(x = term, y = estimate, color = sig)) +
  geom_point() +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  geom_hline(yintercept = 0) +
  coord_flip() +
  labs(title = "OLS coefficients",
       x = "Variable",
       y = "Coefficient") +
  scale_color_manual(name = "Significance level",
                     breaks = c("1% level", "5% level", "10% level", "Higher"), 
                     values = c("slateblue4", "slateblue2", "plum", "grey")) +
  theme_minimal()


# LINEARITY -----------------------------------------------
# (and Heteroskedasticity)

# residuals for y axis
# fitted values for x axis

lin <- data.frame(residuals = residuals(ols4),
                  fitted = fitted(ols4))
ggplot(lin, aes(x = fitted, y = residuals)) +
  geom_point() +
  geom_smooth(color = "slateblue2") +
  theme_minimal() +
  ylab("Residuals") +
  xlab("Fitted values") +
  labs(title = "Linearity and Heteroskedasticity")

# HETEROSKEDASTICITY --------------------------------------

# Breusch-Pagan test for heteroskedasticity
lmtest::bptest(ols4)

# yes, heteroskedasticity
# we need robust standard erros

# NORMALITY -----------------------------------------------

ggplot(lin, aes(x = residuals)) +
  geom_histogram(aes(y = ..density..), fill = "grey") +
  geom_density(color = "slateblue", linewidth = 2) +
  stat_function(fun = dnorm,
                args = list(mean = 0,
                            sd = sd(lin$residuals)),
                color = "grey30", linetype = "dashed", size = 1.5) +
  theme_minimal() +
  labs(title = "Distribution of residuals")

# another plot possibility
qqnorm(residuals(ols4))
qqline(residuals(ols4), col = "red")

hist(residuals(ols4), breaks = 40, col = "gray")



# AUTOCORRELATION -----------------------------------------
# breusch-godfrey test

# does not work because of turkey
lmtest::bgtest(ols4, order = 1)

# so just to show use another model
bgtest(ols, order = 1)

# MULTICOLLINEARITY ---------------------------------------

# variance inflation factor
# highly correlated variables create high variances
car::vif(ols4)

# does not work because on observations in degurba x turkey
# add interaction terms
ols5 <- lm(netinc_20 ~
             degurba +
             sex + 
             age + agesq + 
             activity + 
             birthplace + 
             workinghours + workinghours_sq + workinghours_cu +
             educ +
             degurba:sex,
           data = silc,
           weights = pweight)
car::vif(ols5)


# between whcih pair of variables is the correlation
X <- model.matrix(ols5)
# Drop intercept
X <- X[, -1]
# Compute correlation matrix
cor_matrix <- cor(X)
View(round(cor_matrix, 2))
# also make a heatmap/corplot out of this

# INFLUENCE -----------------------------------------------
# cooks distance shows how much influence one single observation has on the betas
# but outliers can give you additional information
# so you might consider to include them anyway
# or to censor them
# or look at why they are outliers

plot(cooks.distance(ols5))

which(cooks.distance(ols5) > 0.1)
# delete these observations from the sample
subsample <- silc[-c(2116, 
                     2054 ), ]
# estimate the model again
ols5 <- lm(netinc_20 ~
             degurba +
             sex + 
             age + agesq + 
             activity + 
             birthplace + 
             workinghours + workinghours_sq + workinghours_cu +
             educ +
             degurba:sex,
           data = subsample,
           weights = pweight)
plot(cooks.distance(ols5))

