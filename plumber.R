library(plumber)
library(tidyverse)
library(tidymodels)
library(ranger)

# 1. Read data and fit the winning Random Forest model to the entire dataset
census_data <- read_csv("data/nc_census_pums.csv", show_col_types = FALSE) %>%
  mutate(
    sex = factor(sex, levels = c("Female", "Male")),
    education = factor(
      education,
      levels = c(
        "High School or Less",
        "Some College / Associate",
        "Bachelor's Degree",
        "Advanced Degree"
      )
    ),
    age = as.numeric(age),
    gas_cost = as.numeric(gas_cost),
    rent_burden = as.numeric(rent_burden)
  ) %>%
  drop_na(gas_cost, age, sex, education, rent_burden)

# Default values: mean for numeric, most prevalent class for categorical
default_age <- round(mean(census_data$age, na.rm = TRUE), 2)                # 43.68
default_rent_burden <- round(mean(census_data$rent_burden, na.rm = TRUE), 2) # 7.21
default_sex <- names(which.max(table(census_data$sex)))                     # "Female"
default_education <- names(which.max(table(census_data$education)))         # "Some College / Associate"

model_recipe <- recipe(
  gas_cost ~ age + sex + education + rent_burden,
  data = census_data
)

# Use the winning hyperparameters from your vignette
rf_spec <- rand_forest(mtry = 1, trees = 150, min_n = 10) %>%
  set_engine("ranger") %>%
  set_mode("regression")

rf_wf <- workflow() %>%
  add_recipe(model_recipe) %>%
  add_model(rf_spec)

final_model_fit <- fit(rf_wf, data = census_data)

# 2. Define API Endpoints

#* @apiTitle North Carolina Household Gas Cost Prediction API

#* Return author name and rendered GitHub Pages URL
#* @get /info
function() {
  list(
    name = "Tomas Rinne",
    github_pages_url = "https://tjrinne11.github.io/ST558FinalProject/"
  )
}

#* Predict monthly household gas cost
#* @param age:numeric Age in years (default: 43.68)
#* @param sex:string Sex ('Female' or 'Male', default: 'Female')
#* @param education:string Education level (default: 'Some College / Associate')
#* @param rent_burden:numeric Rent burden % of income (default: 7.21)
#* @get /pred
function(age = 43.68, sex = "Female", education = "Some College / Associate", rent_burden = 7.21) {
  p_age <- suppressWarnings(as.numeric(age))
  if (is.na(p_age)) p_age <- default_age
  
  p_rent <- suppressWarnings(as.numeric(rent_burden))
  if (is.na(p_rent)) p_rent <- default_rent_burden
  
  p_sex <- as.character(sex)
  if (!(p_sex %in% levels(census_data$sex))) p_sex <- default_sex
  
  p_edu <- as.character(education)
  if (!(p_edu %in% levels(census_data$education))) p_edu <- default_education
  
  new_obs <- tibble(
    age = p_age,
    sex = factor(p_sex, levels = levels(census_data$sex)),
    education = factor(p_edu, levels = levels(census_data$education)),
    rent_burden = p_rent
  )
  
  pred_res <- predict(final_model_fit, new_data = new_obs)
  
  list(
    inputs = list(age = p_age, sex = p_sex, education = p_edu, rent_burden = p_rent),
    predicted_gas_cost = round(pred_res$.pred[[1]], 2)
  )
}

# ==============================================================================
# Three Example Function Calls to the API:
#
# 1. Default values (mean age, Female, Some College / Associate, mean rent burden):
#    httr::GET("http://localhost:8000/pred") |> httr::content()
#    # or curl: curl -X GET "http://localhost:8000/pred"
#
# 2. 25-year-old Male, High School or Less, 35% rent burden:
#    httr::GET("http://localhost:8000/pred", query = list(age = 25, sex = "Male", education = "High School or Less", rent_burden = 35)) |> httr::content()
#    # or curl: curl -X GET "http://localhost:8000/pred?age=25&sex=Male&education=High%20School%20or%20Less&rent_burden=35"
#
# 3. 65-year-old Female, Advanced Degree, 0% rent burden:
#    httr::GET("http://localhost:8000/pred", query = list(age = 65, sex = "Female", education = "Advanced Degree", rent_burden = 0)) |> httr::content()
#    # or curl: curl -X GET "http://localhost:8000/pred?age=65&sex=Female&education=Advanced%20Degree&rent_burden=0"
# ==============================================================================