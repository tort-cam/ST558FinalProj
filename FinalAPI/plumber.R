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
  select(qtr, down, ydstogo, play_type, shotgun, first_down)|>
  drop_na()|>
  mutate(across(c(qtr, down, play_type, shotgun, first_down), as.factor))

defaults <- plays |>
  select(-c(first_down))|>
  summarize(
    across(where(is.numeric), ~mean(.x)),
    across(where(is.factor), ~ names(which.max(table(.x))))
  )

lvls <- lapply(plays[c("qtr", "down", "play_type", "shotgun")], levels)

## Fitting the best model again - Classification Tree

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
#*
#* === Example 1 === http://127.0.0.1:12709/predict?qtr=1&down=3&ydstogo=5&play_type=run&shotgun=0 <br>
#*  Quarter: 1 <br>
#*  Down: 3 <br>
#*  Yards to go: 5 <br>
#*  Play type: run <br>
#*  Shotgun: 0 <br>
#*  Outcome: 32.5% chance of first down <br>
#*  
#* === Example 2 === http://127.0.0.1:12709/predict?qtr=4&down=4&ydstogo=1&play_type=run&shotgun=0 <br>
#*  Quarter: 4 <br>
#*  Down: 4 <br>
#*  Yards to go: 1 <br>
#*  Play type: run <br>
#*  Shotgun: 0 <br>
#*  Outcome: 71.3% chance of first down <br>
#*  
#* === Example 3 === http://127.0.0.1:12709/predict?qtr=2&down=3&ydstogo=9&play_type=pass&shotgun=1 <br>
#*  Quarter: 2 <br>
#*  Down: 3 <br>
#*  Yards to go: 9 <br>
#*  Play type: pass <br>
#*  Shotgun: 1 <br>
#*  Outcome: 28.6% chance of first down <br>
#*  
#* @param qtr:int Quarter (1-4)
#* @param down:int Down (1-4)
#* @param ydstogo:numeric Yards to go
#* @param play_type:string 'pass' or 'run'
#* @param shotgun:int 1 if shotgun, 0 if not
#* @tag Prediction
#* @serializer text
#* @get /predict

function(qtr = defaults$qtr, 
         down = defaults$down, 
         ydstogo = defaults$ydstogo, 
         play_type = defaults$play_type, 
         shotgun = defaults$shotgun, 
         res) {
  
  # Basic validation
  if (is.na(ydstogo) || ydstogo <= 0) {
    res$status <- 400
    return(list(error = "ydstogo must be a positive number"))
  }
  if (!as.character(qtr) %in% lvls$qtr ||
      !as.character(down) %in% lvls$down ||
      !as.character(play_type) %in% lvls$play_type ||
      !as.character(shotgun) %in% lvls$shotgun) {
    res$status <- 400
    return(list(error = "One or more inputs have invalid values",
                allowed = lvls))
  }
  
  new_play <- tibble(
    qtr       = factor(as.character(qtr),       levels = lvls$qtr),
    down      = factor(as.character(down),      levels = lvls$down),
    ydstogo   = as.numeric(ydstogo),
    play_type = factor(as.character(play_type), levels = lvls$play_type),
    shotgun   = factor(as.character(shotgun),   levels = lvls$shotgun)
  )
  
  p <- predict(model, new_play, type = "prob")
  
  paste0("A ", c("1st","2nd","3rd","4th")[as.integer(down)], " & ", 
         round(as.double(ydstogo), 2), " ",
         play_type, " in the ", 
         c("1st","2nd","3rd","4th")[as.integer(qtr)], " quarter from a ", 
         c("non-shotgun", "shotgun")[as.integer(shotgun)+1] ," formation has a ",
         scales::percent(p$.pred_1, accuracy = 0.1),
         " chance of achieving a first down.")
}
 
#* @tag Info
#* @serializer text
#* @get /info
function(){
  paste0("API made by Cameron Mullaney\n",
         "Github Pages Site URL:\n https://tort-cam.github.io/ST558FinalProj/Modeling.html"
    )
}

# Programmatically alter your API
#* @plumber
function(pr) {
    pr %>%
        # Overwrite the default serializer to return unboxed JSON
        pr_set_serializer(serializer_unboxed_json())
}
