library(tidyverse)
library(tidymodels)
library(ggplot2)
library(corrplot)
library(ggthemes)
library(stargazer)
library(data.table)
library(naniar)
library(AER)
library(sandwich)
library(lmtest)
library(stringr)
tidymodels_prefer()

setwd("C:/Users/Mikinaldo/Documents/MSU projects")

foodcons <- read.csv("Gendered Activities/Post Planting Wave 5/Household/sect6b_plantingw5.csv")
ppactivity <- read.csv("Gendered Activities/Post Planting Wave 5/Household/sect4b_plantingw5.csv")
ppinfra <- read.csv("Gendered Activities/Post Planting Wave 5/community/sectc5_plantingw5.csv")


n_distinct(foodcons$hhid)
n_distinct(ppactivity$hhid)
n_distinct(ppinfra$ea)

foodcons_ <- foodcons %>% 
  select(zone, sector, ea, hhid, item_cd, s6bq8)%>% 
  filter(!is.na(s6bq8))

n_distinct(foodcons_$hhid)

hhspending <- foodcons_ %>% 
  group_by(zone, ea, sector, hhid) %>% 
  summarise(total_spending = sum(as.numeric(s6bq8), na.rm = TRUE))

nrow(hhspending)

ppactivity <- ppactivity %>% 
  select(zone, ea, sector, hhid, indiv, Sec4b_labor_activity__id, s4bq1) %>% 
  filter(s4bq1 == "1. YES")

n_distinct(ppactivity$hhid)

#### Grouping Household Activities

farmer <- "1. Farmer (on your own or on your family farm)"
wholesaler <- "9. Sales / wholesale trade / shop-keeper (warehouse)"
retailer <- "10. Sales / retail trade (street vendor)"

hh_type <- ppactivity %>%
  filter(s4bq1 == "1. YES") %>%
  mutate(
    is_farmer = Sec4b_labor_activity__id == farmer,
    is_wholesaler = Sec4b_labor_activity__id == wholesaler,
    is_retailer = Sec4b_labor_activity__id == retailer
  ) %>%
  group_by(zone, ea, sector, hhid) %>%
  summarise(
    any_farmer = any(is_farmer),
    any_wholesaler = any(is_wholesaler),
    any_retailer = any(is_retailer)
  ) %>%
  mutate(
    hh_activity = case_when(
      any_farmer & !any_wholesaler & !any_retailer ~ "farmers only",
      !any_farmer & any_wholesaler & !any_retailer ~ "wholesalers only",
      !any_farmer & !any_wholesaler & any_retailer ~ "retailers only",
      any_farmer & any_wholesaler & !any_retailer ~ "farmers and wholesalers",
      any_farmer & !any_wholesaler & any_retailer ~ "farmers and retailers",
      !any_farmer & any_wholesaler & any_retailer ~ "wholesalers and retailers",
      any_farmer & any_wholesaler & any_retailer ~ "farmers and wholesalers and retailers",
      TRUE ~ "others"
    )
  )

n_distinct(hh_type$hhid)

#### Merging Food Spending and Activities
hh_type <- hh_type %>% 
  select(zone, ea, sector, hhid, hh_activity)

hh_summary <- hh_type %>% 
  left_join(hhspending, by = c("zone", "ea", "sector", "hhid"))

n_distinct(hh_summary$hhid)

#checking missing data
hh_summary <- data.table(hh_summary)
hh_type <- data.table(hh_type)

hh_summary[is.na(total_spending),]
hh_summary[is.na(total_spending), .N]

# Rows in hh_type not in hhspending
hh_type[!hhspending, on = "hhid"]
hh_type[!hhspending, on = "hhid", .N]

hh_summary <- drop_na(hh_summary)

n_distinct(hh_summary$hhid)





### Summary of spending by activities
activity_summary <- hh_summary %>% 
  group_by(hh_activity) %>% 
  summarise(
    n_households = n(),
    average_spending = mean(total_spending, na.rm = TRUE)
  )

activity_summary <- activity_summary %>%
  bind_rows(
    tibble(
      hh_activity = "sum",
      n_households = sum(activity_summary$n_households)
    )
  )

desired_order <- c(
  "farmers only",
  "wholesalers only",
  "retailers only",
  "farmers and wholesalers",
  "farmers and retailers",
  "wholesalers and retailers",
  "farmers and wholesalers and retailers",
  "others",
  "sum"
)

activity_summary <- activity_summary %>%
  mutate(hh_activity = factor(hh_activity, levels = desired_order)) %>%
  arrange(hh_activity) %>% 
  mutate(hh_activity = as.character(hh_activity))


stargazer(activity_summary, type = "latex", out = "hh_act_sum.tex", summary = FALSE, digits = 2)


## For households involved in wholesale or retail
ea_iv <- hh_summary %>%
  group_by(zone, ea, sector) %>%
  summarise(
    n_hh = n(),
    fa_only = mean(hh_activity == "farmers only", na.rm = TRUE) * 100,
    wh_or_ret = mean(str_detect(tolower(hh_activity), "wholesaler|retail"),
                         na.rm = TRUE) * 100,
    .groups = "drop"
  )

hh_iv <- hh_summary %>% 
  left_join(ea_iv, by = c("zone", "ea", "sector")) %>% 
  mutate(hh_activity = relevel(as.factor(hh_activity), ref = "others"))


## For household whose sole activity is wholesale or retail
ea_iv_1 <- hh_summary %>%
  group_by(zone, ea, sector) %>%
  summarise(
    n_hh = n(),
    fa_only = mean(hh_activity == "farmers only", na.rm = TRUE) * 100,
    wh_or_ret = mean(hh_activity %in% c("wholesalers only", "retailers only"), na.rm = TRUE) * 100,
    .groups = "drop"
  )

hh_iv_1 <- hh_summary %>% 
  left_join(ea_iv_1, by = c("zone", "ea", "sector")) %>% 
  mutate(hh_activity = relevel(as.factor(hh_activity), ref = "others"))




############# OLS Instrumental Variable Regressions

lm_model <- lm(total_spending ~ hh_activity, data = hh_iv)
summary(lm_model)

iv_model <- ivreg(total_spending ~ hh_activity | fa_only + wh_or_ret, data = hh_iv)
summary(iv_model)

iv_model1 <- ivreg(total_spending ~ hh_activity | fa_only + wh_or_ret, data = hh_iv_1)
summary(iv_model1)


# All categories as instrument

ea_iv_2 <- hh_summary %>%
  group_by(zone, ea, sector) %>%
  summarise(
    fa_only   = mean(hh_activity == "farmers only", na.rm = TRUE) * 100,
    wh_only = mean(hh_activity == "wholesalers only", na.rm = TRUE) * 100,
    ret_only = mean(hh_activity == "retailers only", na.rm = TRUE) * 100,
    fa_and_wh = mean(hh_activity == "farmers and wholesalers", na.rm = TRUE) * 100,
    fa_and_ret   = mean(hh_activity == "farmers and retailers", na.rm = TRUE) * 100,
    wh_and_ret   = mean(hh_activity == "wholesalers and retailers", na.rm = TRUE) * 100,
    fa_wh_ret   = mean(hh_activity == "farmers and wholesalers and retailers", na.rm = TRUE) * 100,
    .groups = "drop"
  )

hh_iv_2 <- hh_summary %>% 
  left_join(ea_iv_2, by = c("zone", "ea", "sector")) %>% 
  mutate(hh_activity = relevel(as.factor(hh_activity), ref = "others"))

#IV Regression

iv_model_2 <- ivreg(total_spending ~ hh_activity | fa_only + wh_only + ret_only + fa_and_wh + fa_and_ret + wh_and_ret + fa_wh_ret, data = hh_iv_2)
summary(iv_model_2)



# Creating region variable

hh_iv_2 <- hh_iv_2 %>% 
  mutate(
    region = case_when(
      zone %in% c("1. North Central", "2. North East", "3. North West") ~ "North",
      zone %in% c("4. South East", "5. South South", "6. South West") ~ "South",
      TRUE ~ NA_character_))

## IV regression by region
hh_iv_north <- hh_iv_2 %>% 
  filter(region == "North")

hh_iv_south <- hh_iv_2 %>% 
  filter(region == "South")

iv_model_north <- ivreg(total_spending ~ hh_activity | fa_only + wh_only + ret_only + fa_and_wh + fa_and_ret + wh_and_ret + fa_wh_ret, data = hh_iv_north)
summary(iv_model_north)

iv_model_south <- ivreg(total_spending ~ hh_activity | fa_only + wh_only + ret_only + fa_and_wh + fa_and_ret + wh_and_ret + fa_wh_ret, data = hh_iv_south)
summary(iv_model_south)


stargazer(lm_model, iv_model_2, iv_model_north, iv_model_south, type = "latex", out = "all_reg_results.tex", summary = FALSE, digits = 2)



##Post estimation

summary(iv_model_2, diagnostics = TRUE)
summary(iv_model_north, diagnostics = TRUE)
summary(iv_model_south, diagnostics = TRUE)



#---------------------------------------
# Function to extract diagnostics
#---------------------------------------
extract_diag <- function(model){
  s <- summary(model, diagnostics = TRUE)
  d <- as.data.frame(s$diagnostics)
  d <- cbind(test = rownames(d), d)  # move rownames into a real column
  rownames(d) <- NULL
  return(d)
}

#---------------------------------------
# Extract diagnostics for each model
#---------------------------------------
diag_full  <- extract_diag(iv_model_2)
diag_north <- extract_diag(iv_model_north)
diag_south <- extract_diag(iv_model_south)

# Add model labels
diag_full$model  <- "Full sample"
diag_north$model <- "North"
diag_south$model <- "South"

#---------------------------------------
# Combine into one long table
#---------------------------------------
combined <- rbind(diag_full, diag_north, diag_south)

# Put 'model' as the first column, keep everything else in whatever order it already has
col_order <- c("model", setdiff(names(combined), "model"))
combined  <- combined[, col_order]

# Optional: check names if you want to see them
print(names(combined))
print(combined)

#---------------------------------------
# Export to LaTeX
#---------------------------------------
stargazer(combined,
          summary  = FALSE,
          rownames = FALSE,
          digits   = 2,
          title    = "IV Diagnostic Tests for All Models",
          out      = "all_diagnostics.tex")



















