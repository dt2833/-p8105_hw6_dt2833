or_ci = function(city_state_name) {
  
  city_state_df = 
    homicide_df|> 
    filter(city_state == city_state_name) |> 
    mutate(victim_race = fct_relevel(victim_race, "White")) |> 
    select(resolved, victim_age, victim_race, victim_sex)
  
  city_state_logistic = 
  city_state_df |> 
  glm(resolved ~ victim_age + victim_race + victim_sex, data =_, family = binomial()) 
  
  
  city_state_logistic |> 
    broom::tidy()|> 
    mutate(OR = exp(estimate), 
           CI_lower = round(exp(estimate - (1.96*(std.error))),3),
           CI_upper = round(exp(estimate + (1.96*(std.error))),3),
           CI= paste0("(", CI_lower, ", " ,CI_upper, ")")) |>
    select(term, OR,  CI_lower, CI_upper, CI) |> 
    filter(term == "victim_sexMale" )
}