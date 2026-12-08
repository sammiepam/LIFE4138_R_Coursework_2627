########
#Description: This script processes data about Pumpkins! Specifically pumpkins from the pumpkins.csv about different countries entered across different competitons around the world. 
#This function allows for summary of the data set as well as selecting and comparing pumpkins from three different countries. 
#######

#libraries
library(dplyr)
library(tidyr)
library(ggplot2)


#Input 
INPUT_CSV <- "pumpkins_02.csv"

#Read in the pumpkins.csv data 

load_data <- function(file) {
  
  df <- read.csv(file)
  
  print('Data successfully loaded')
  return(df)
}

#Heaviest pumpkin
heaviest_pumpkins <- function(df) {
  #Filter for heaviest pumpkin
  heaviest_pump <- df %>%
    filter(weight_lbs == max(weight_lbs, na.rm = TRUE)) %>%
    select(weight_lbs, city, country, id) 
  #print the heaviest pumpkin
    print(heaviest_pump)
  
  return(heaviest_pump)
}

#Pounds to kg 
pounds_to_kg <- function(lbs) {
  
  kg <- lbs * 0.453592
  
  return(kg)
}

#New column for pounds to kg
kg_column <- function(df) {
  #calling the function made earlier and using mutate() to put the output into a new column
  df <- df %>% 
        mutate(weight_kg = pounds_to_kg(weight_lbs))
  print('Conversion successfully done')
  return(df)
  
}

#Weight class calculations 
weight_class <- function(df) {
  #using mutate and case_when to make a new column with the weight classes
  df <- df %>%
    mutate(weight_class = case_when(
      weight_kg <= 100 ~ "light",
      weight_kg <= 500 ~ "medium",
      weight_kg > 500 ~ "heavy"
    )
    )
  
  #make the column a factor
  df$weight_class <- as.factor(df$weight_class)
  
  print("New column 'weight_class' successfully made")
  return(df)
  
}

#Relationship difference plot
relationship_difference <- function(df) {
#filter the plot for na values so they are not plotted. Only values greater than 0 
relationship_weight_plot <- df %>% 
  filter(!is.na(est_weight), est_weight > 0) %>%
  ggplot(aes(x = est_weight, y = weight_lbs, colour = weight_class)) +
  geom_point(size =1, alpha = 0.25) +
  theme_minimal(base_size = 10) +
  labs(
    x = "Estimated weight in lbs",
    y = "Actual weight in lbs",
    title = 'Relationship between estimated weight and actual weight'
  )
#saving the plot
ggsave("relationship_weight_plot.png", plot = relationship_weight_plot, dpi = 300, height=9, width=11)
print('plot saved successfully') 
  return (relationship_weight_plot)
}

#Pumpkins from three countries
countries_csv <- function(df) {
  #use isin to filter the column 'country' for three countries
  countriescsv <- df %>%
    filter(country %in% c('Italy', 'Finland', 'France')) 
  #write to csv
  print("Successfully written to csv")
    write.csv(countriescsv, file="countries_pumpkins.csv", row.names = FALSE)
    
  
  return (countriescsv)
}

#Summary of countriescsv:
#mean weight, highest mean pumpkin weight, mean weight of each variety of pumpkin for each of the countries, which variety in which country had the lowest mean weight
summary_countries <-function(countriescsv) {
  
  #Mean pumpkin weight for each country
  mean_weight <- countriescsv %>%
    group_by(country) %>%
    summarise(
      mean = mean(weight_kg, na.rm = TRUE)
    )
  #Show table
  print(mean_weight)
  #filter for max weight
  mean_weight_max <- mean_weight %>%
    filter(mean == max(mean, na.rm = TRUE)) %>%
    select(country, mean)
  
  #print the mean weight of the highest country
  print(mean_weight_max)
  
  #Mean weight for each variety of pumpkin for each country
  mean_weight_variety <- countriescsv %>%
    group_by(country, variety) %>%
    summarise(
      mean_weight_var = mean(weight_kg)
    )
  
  print(mean_weight_variety)
  #Country with lowest mean weight
  lowest_weight <- countriescsv %>%
    group_by(country) %>%
    summarise(
      lowest_weight_var = min(weight_kg, na.rm = TRUE)
    )
  #filter the lowest_weight column for the minimum value and select the country with that value
  country_lowest_variety <- lowest_weight %>%
    filter(lowest_weight_var == min(lowest_weight_var, na.rm = TRUE)) %>%
    select(country, lowest_weight_var)
  #print the country
  print(country_lowest_variety)
  
  #need to use list to return multiple variables
  return(list(mean_weight = mean_weight, mean_weight_variety=mean_weight_variety))
  
}

#Function to plot pumpkin weight distributions
relationship_difference_countries<- function(countriescsv) {
  
  relationship_countires_plot <- ggplot(countriescsv, aes(x=country, y=weight_kg)) +
    geom_boxplot(
      fill = "lightblue",
      colour = "black",
    ) +
    labs(
      title = "Relationship of mean weight between countries",
      x = "Country",
      y = "Mean weight in kg"
    )
  #show the plot
  relationship_countires_plot
  #save the plot
  ggsave("relationship_differences_plot.png", plot = relationship_countires_plot, dpi=300, height = 9 , width = 11)
  
}

#Facet plot with varieties and mean mass 
facet_variety_plot <- function(countriescsv) {
  
factet_plot <- ggplot(countriescsv, aes(x=country, y=weight_kg, fill=country)) +
  geom_boxplot () +
  facet_wrap(~variety, nrow = 3) + #1 column so each plot is on top of each other
  theme(axis.text.x = element_text(angle =90, hjust = 1, size = 12)) + #to rotate the labels  +
  labs(
    x= "variety",
    y= "Weight kilograms"
  ) + theme(legend.position = "none") + #get rid of the figure legend since it was clunky 
  theme_minimal(base_size = 10) #cleaner theme
#show the plot
factet_plot
#save the plot
ggsave("facet_plot.png", plot = factet_plot, dpi=300, height = 9, width = 11)

  return(factet_plot)

}

#Function to run the script
main <- function(input) {
  #load libraries 
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  #load data 
  df <- load_data(input)
  #heaviest pumpkins
  heaviest <- heaviest_pumpkins(df)
  #Pounds to Kg with new column 
  df <- kg_column(df)
  #Weight class calculations
  df <- weight_class(df)
  #relationships weight difference plot 
  relationship_weight_pl <- relationship_difference(df)
  #New countries csv 
  countries <- countries_csv(df)
  #Countries summary 
  country_summary <- summary_countries(countries)
  #Relationship weight difference for countries plot
  relationship_weight_countries_pl <- relationship_difference_countries(countries)
  #facet variety plot 
  facet_plot <- facet_variety_plot(countries)
  
  return (df)
}

#Run the script
main(INPUT_CSV)
