#Fixed R code
#############

# Description of code function: Series of functions to sort data from the insect_growth.csv. Used to create summary statistics of insect growth across different treatment levels as well as produce sorted csvs. 

# Suggested improvements: Use the summary statistics to plot a graph of growth against treatment across the different days. 

#############

#Library needed for the script
library(dplyr)
library(tidyr)

#Setting input and outputs as easy to call variables
INPUT_CSV <- "insect_growth.csv"

OUTPUT_LONG <- "insect_growth_long.csv"
OUTPUT_SUMMARY <- "growth_summary.csv"
OUTPUT_GROWTH <- "percentage_growth.csv"
OUTPUT_GROWTH_SUMMARY <- "percentage_growth_summary.csv"
OUTPUT_WIDE <- "growth_summary_wide.csv"
OUTPUT_TRANSPOSED <- "growth_summary_transposed.csv"

#Setting groups as easy to call vectors
TREATMENTS <- c("Low", "Moderate", "High")
MEASUREMENT_DAYS <- c(0, 7, 14, 21)

#Function to load data into the script
load_data <- function(filename) {
  
  df <- read.csv(filename)
  
  #Check for required columns in the df
  required_columns <- c(
    "individual",
    "treatment",
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  #If there are missing columns raise an error with the missing column found. 
  #If found stop the script. 
  missing <- setdiff(required_columns, names(df))
  
  if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }
  
  #If there are duplicated individuals in the individual column then stop the script
  if (any(duplicated(df$individual))) {
    stop("Duplicate individual identifiers found")
  }
  
  #Create a dictionary for the mass_columns
  mass_columns <- c(
    "mass_day0",
    "mass_day7",
    "mass_day14",
    "mass_day21"
  )
  
  #Check that every value in the mass columns is numeric
  #if not raise a warning and stop the script
  if (!all(sapply(df[mass_columns], is.numeric))) {
    stop("Body mass columns must contain numeric values")
  }
  
  return(df) 
}

#function to reshape the data into long format
reshape_data <- function(df) {
  
  #Pivot the column longer (increases rows and reduces columns)
  long_data <- df %>%
    pivot_longer(
      cols = starts_with("mass_day"), #Pivot the columns starting with mass_day
      names_to = "day", #Creates categories of the original day in a column "day"
      values_to = "mass_mg" #Name of the new column is "mass_mg"
      #Correction: mass_mg is called several times later so better to change this to mass_mg here
    )
  
  #makes the column "day" numeric (removing the string mass_day)
  long_data$day <- as.numeric(
    sub("mass_day", "", long_data$day) #replace mass_day with nothing so its just a number
  )
  
  return(long_data)
}

#Clean the data in
clean_data <- function(df) {
  
  #Filter for treatments in the vector created TREATMENTS
  df <- df %>%
    filter(treatment %in% TREATMENTS)
  
  #Filter for high treatment and remove it from the data frame
  df <- df %>%
    filter(treatment !="High") #do not include those with high treatment
  
  #Filter for the days mentioned in the vector Measurement_days
  #If they are not in the vector then remove them
  df <- df %>%
    filter(day %in% MEASUREMENT_DAYS)
  
  #Check if there are any missing values in the column "mass_mg"
  df <- df %>%
    filter(!is.na(mass_mg)) #Correction: now this function works as the data is pivoted with correct column names
  
  #Filter the mass_mg column for those greater than zero 
  df <- df %>%
    filter(mass_mg > 0)
  
  #Arrange the column in treatment, individual, day
  df <- df %>%
    arrange(treatment, individual, day)
  
  return(df)
}

#Function to calculate the summary of the the dataframe
calculate_summary <- function(df) {
  
  #Summary df is formed from treatment and day
  summary <- df %>%
    group_by(treatment, day) %>% #group by of the treatment and the day 
    summarise( #Summarise function which aggregates many statistical functions
      mean_mass = mean(mass_mg), #Mean of mass_mg column
      sd_mass = sd(mass_mg), #standard deviation of mass_mg
      n = n(), #Count of the number of rows in the df
      .groups = "drop" #Remove the grouping structure and return an ungrouped table
    )
  
  #Calculate SEM from the sd_mass and n values stored earlier
  summary$sem <- summary$sd_mass / sqrt(summary$n)
  
  #Arrange the column by treatment and day 
  summary <- summary %>%
    arrange(treatment, day)
  
  return(summary)
}

#Function to calculate growth of the insects across the days
calculate_growth <- function(df) {
  
    #New df called growth_data 
    #Filters the day column for the days 0 and 21
  growth_data <- df %>%
    filter(day %in% c(0, 21))
  
  #Growth data pivot wider (increase columns and reduce rows)
  growth_data <- growth_data %>%
    pivot_wider(
      id_cols = c(individual, treatment), #id columns - set of columns to uniquely identify each observation - in this case individual, treatment
      names_from = day, #Describe which column to get the name of the output columns - in this case the day column
      values_from = mass_mg, #describe which column to get the values from - in this case the mass_mg column
      names_prefix = "day" #string added at the start of every variable name - in this case day
    )
  
  #Filter growth_data to check if there are any missing values in the day 0 AND day 21 columns. 
  #So only keep rows that have data in day 0 and 21
  growth_data <- growth_data %>%
    filter(!is.na(day0) & !is.na(day21))
  
  #Mutate() - creates a new columns that are functions of existing variables. 
  #New column called percentage_growth created as a function of percentage difference of insect weight. 
  growth_data <- growth_data %>%
    mutate(
      percentage_growth = ((day21 - day0) / day0) * 100 #Correction: percentage growth is *100 not *1000
    )
  
  #Arrange the new df by treatment and individual
  growth_data <- growth_data %>%
    arrange(treatment, individual)
  
  return(growth_data)
}

#Function to summarise the growth_data table
summarise_growth <- function(df) {
  
  #Group by treatment and use the summarise() function 
  growth_summary <- df %>%
    group_by(treatment) %>%
    summarise(
      mean_growth = mean(percentage_growth), #mean of percentage_growth now called mean_growth
      sd_growth = sd(percentage_growth), #standard deviation of percentage_growth now called sd_growth
      n = n(), #Correction: typo...from nn() to n() 
      #Counts of the rows
      .groups = "drop" #Remove the grouping structure and return an ungrouped table
    )
  
  #Calculate the SEM using the stored mean_growth and counts
  growth_summary$sem <- growth_summary$sd_growth /
    sqrt(growth_summary$n)
  
  return(growth_summary)
}


#Reshape the summary table
reshape_summary <- function(summary) {
  
  #Mean data with the values from treatment, day and mean_mass
  mean_data <- summary %>%
    select(treatment, day, mean_mass)
  
  #Wide summary of the mean_data
  wide_summary <- mean_data %>%
    pivot_wider(
      names_from = treatment, #Describe which column to get the name of the output columns - in this case the treatment column
      values_from = mean_mass #describe which column to to get the values from - in this case the mean_mass column
    )
  
  #Arrange the wide_summary by day
  wide_summary <- wide_summary %>%
    arrange(day)
  
  #Create a matrix of the mass
  #Exclude the high treatment values
  mass_matrix <- as.matrix(
    wide_summary[, TREATMENTS !="High"] #Correction: cannot reshape without excluding the "high" column since it does not exist in our original summary table created earlier. 
  )
  
  #Transpose the mass_matrix 
  transposed <- t(mass_matrix)
  
  #Make the transposed matrix a dataframe
  transposed <- as.data.frame(transposed)
  
  #Uses the function names() and paste() to rename the columns in the matrix to day1... etc using the values stored in the column day in the wide_summary df
  names(transposed) <- paste0(
    "day",
    wide_summary$day
  )
  
  #using rownames() to set row names for the column treatment in the new transposed list
  transposed$treatment <- rownames(transposed)
  
  #For the transposed list select the column treatment every other column is put after treatment column using everything() 
  transposed <- transposed %>%
    select(treatment, everything())
  
  #Return a list of the two df wide_summary and transposed. R cannot return multiple values so have to format it into a list using list()
  return(
    list(wide = wide_summary, transposed = transposed))
}
#Function to export the results created using the script
export_results <- function(long_data,
                           summary,
                           growth_data,
                           growth_summary,
                           reshaped) {
  
  #Write a csv of the long_data into the output_long variable
  write.csv(
    long_data,
    OUTPUT_LONG,
    row.names = FALSE
  )
  #Write a csv of the summary into the output_summary variable
  write.csv(
    summary,
    OUTPUT_SUMMARY,
    row.names = TRUE
  )
  
  #Write a csv of the growth_data into the output_growth variable
  write.csv(
    growth_data,
    OUTPUT_GROWTH,
    row.names = FALSE
  )
  #Write a csv of the growth_summary into the output_growth_summary variable
  write.csv(
    growth_summary,
    OUTPUT_GROWTH_SUMMARY,
    row.names = FALSE
  )
  #Writw a csv of the wide column in the reshaped df into the output_wide variable
  write.csv(
    reshaped$wide,
    OUTPUT_WIDE,
    row.names = FALSE
  )
  #Write a csv of the transposed column in the reshaped df into the output_transposed variable
  write.csv(
    reshaped$transposed,
    OUTPUT_TRANSPOSED,
    row.names = FALSE
  )
  #Send a message that all results are successful when done
  cat("All results exported successfully.\n")
}

#Improvement: Commands to run the script as one function
main <- function(input){
    #loading the dat
  df <- load_data(INPUT_CSV)
    #reshaping the data using the long data
  long_data <- reshape_data(df)
    #cleaning the data using the long_data and overwriting it
  long_data <- clean_data(long_data)
    #summarising using long data and creating the summary
  summary <- calculate_summary(long_data)
    #growth_data using the long_data
  growth_data <- calculate_growth(long_data)
    #growth summary using the growth_data
  growth_summary <- summarise_growth(growth_data)
    #reshaped summary using the summary data
  reshaped <- reshape_summary(summary)
  #improvement: add a way to export the results using the export_results function
  results <- export_results(long_data, summary, growth_summary, reshaped$wide, reshaped$transposed)

  #output the body mass summary from the summary function
  cat("\nBody mass summary:\n")
  print(summary)

  #Output the percentage growth summary from the summarise_growth function
  cat("\nPercentage growth summary:\n")
  print(growth_summary)

  return(df, long_data, summary, growth_data, growth_summary, reshaped, results)
}

#Run the script
main(INPUT_CSV)
