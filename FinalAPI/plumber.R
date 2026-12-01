#
# This is a Plumber API. You can run the API by clicking
# the 'Run API' button above.
#
# Find out more about building APIs with Plumber here:
#
#    https://www.rplumber.io/
#

library(plumber)
library(tidyverse)
library(tidymodels)
library(tree)
library(RKaggle)

#* @apiTitle ST558 Final API
#* @apiDescription yep that's what it is

df <- RKaggle::get_dataset("maxhorowitz/nflplaybyplay2009to2016")
all_plays <- df[[3]]
remove(df)

plays <- all_plays |>
  filter(qtr < 5, play_type %in% c("pass", "run"))|>
  mutate(first_down = factor(
    if_else(first_down_rush == 1 | first_down_pass == 1 | 
              rush_touchdown == 1 | pass_touchdown == 1, 1, 0),
    levels = c(1,0)
  )
  )|>
  select(play_id, qtr, down, ydstogo, play_type, shotgun, first_down)|>
  drop_na()|>
  mutate(across(c(qtr, down, play_type, shotgun, first_down), as.factor))

defaults <- plays |>
  select(-c(first_down, play_id))|>
  summarize(
    across(where(is.numeric), ~mean(.x)),
    across(where(is.factor), ~ names(which.max(table(.x))))
  )

best <- decision_tree( ## Values from Modeling.qmd
  tree_depth      = 12,        
  cost_complexity = 8.858668e-10,   
  min_n           = 20         
) |>
  set_engine("rpart") |>
  set_mode("classification")

model <- workflow() |>
  add_formula(first_down ~ .) |>
  add_model(best) |>
  fit(data = plays)


#* Predict the probability of a first down on a play
#* @param qtr:int Quarter (1-4)
#* @param down:int Down (1-4)
#* @param ydstogo:numeric Yards to go
#* @param play_type:string "pass" or "run"
#* @param shotgun:int 1 if shotgun, else 0
#* @get /predict


# Programmatically alter your API
#* @plumber
function(pr) {
    pr %>%
        # Overwrite the default serializer to return unboxed JSON
        pr_set_serializer(serializer_unboxed_json())
}
