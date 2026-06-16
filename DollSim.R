### Initialize ### -----

set.seed(82039)
rm(list=ls())
library(dplyr)


### Set up inputs ### -----

num_generic_varieties = 4
num_generic_dolls_each = 18

num_iterations = 50000


### Create a basic dataframe for the doll production ----

# The dataframe will represent a set of dolls as they are produced -
# That is, 5 different types of dolls,
# 4 generic varieties with 18 each,
# then 1 special doll.
# This captures the weighting of the doll production. 

doll_type = c()

for(variety in 1:num_generic_varieties){
  name = paste0('generic_', variety)
  for(iteration in 1:num_generic_dolls_each){
    doll_type = append(doll_type, name)
  }
}

doll_type = append(doll_type, 'special')

doll_population_df = as.data.frame(doll_type)

# Also, set up variables

clean_sim_setup = function(){
  dolls_drawn <<- c()
  special_drawn <<- c()
}

clean_sim_setup()

### Create a function to select a doll from a dataframe ----

doll_select = function(doll_set_df){
  result = sample(doll_set_df[,1], 1)
  return(result)
}

### Create a function to subset the dataframe, removing a particular kind of doll ----

doll_df_filter = function(doll_set_df, variety_to_remove){
  doll_subset_df = doll_set_df[doll_set_df[[1]] != variety_to_remove, ] %>% as.data.frame()
  names(doll_subset_df) = names(doll_set_df)
  return(doll_subset_df)
}

### Function to draw a set of dolls -----


draw_doll_set = function(fun_doll_population_df = doll_population_df, fun_num_generic_varieties = num_generic_varieties){
  # Draws
  for(draw_num in 1:fun_num_generic_varieties){
    if(draw_num == 1){
      draw_pool = fun_doll_population_df
      draws_vector = c()
    }
    drawn_doll = doll_select(draw_pool)
    draw_pool <- doll_df_filter(draw_pool, drawn_doll)
    draws_vector <- append(draws_vector, drawn_doll)
  }
  # Now convert to string
  # Ik it's inefficient but I think this is a flexible way to do it
  for(i in 1:length(draws_vector)){
    if(i == 1){
      draws_string = paste0(draws_vector[i],', ')
    }
    else if(i < length(draws_vector)){
      draws_string = paste0(draws_string, draws_vector[i], ', ')
    }
    else{
      draws_string = paste0(draws_string, draws_vector[i])
    }
  }
  return(draws_string)
}

draw_doll_set()


### Function to check if the drawn set of dolls (stored as string) has the special doll -----

check_special = function(results_string){
  result_numeric = ifelse(grepl('special', results_string, TRUE), 1, 0)
  return(result_numeric)
}


### Begin iteration, storing data in dolls_drawn and special_drawn ----

for(i in 1:num_iterations){
  # Print progress
  
  if(i %% 100 == 0){
    print(paste0('Iteration: ', i))
  }
  
  drawn_dolls = draw_doll_set()
  result = check_special(drawn_dolls)

  
  dolls_drawn = append(dolls_drawn, drawn_dolls) # Naming failure :p
  special_drawn = append(special_drawn, result)
}

result_df = data.frame(dolls_drawn, special_drawn)

### Print main result ---

probability = round(mean(result_df$special_drawn), 4)

print(paste0('Main result: Calculated Probability = ', probability * 100, '%'))