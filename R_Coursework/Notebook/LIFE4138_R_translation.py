import pandas as pd
import numpy as np

#Input .csv
input_csv = "insect_growth.csv"

#Outputs
output_long = "insect_growth_long.csv"
output_summary = "growth_summary.csv"
output_growth = "percentage_growth.csv"
output_growth_summary = "percentage_growth_summary.csv"
output_wide = "growth_summary_wide.csv"
output_transposed = "growth_summary_transposed.csv"

#Treatment dictionary 
treatments = {
    "Low", "High", "Moderate"
}

#Measurement days dictionary
measurement_days = {
    "0", "7", "14", "21"
}

#Numeric columns 

#Function to load the data 
def load_data(file): 
    df = pd.read_csv(file)

    #required columns 
    required_columns = {
        "individual",
        "treatment", 
        "mass_day0", 
        "mass_day7", 
        "mass_day14",
        "mass_day21"
    }

    #check if the data has the required columns 
    
    missing = required_columns - set(df.columns)

    if missing: 
        raise ValueError(
            f"Missing required columns: {missing}"
        )

    #Check if there are duplicate individulas 

    duplicate = df.duplicated(subset=['individual'])

    if duplicate.any():
        raise ValueError("Duplicate individual indentifiers found")

    #Mass columns dictionary 
    mass_columns = {
        "mass_day0",
        "mass_day7",
        "mass_day14", 
        "mass_day21"
    }

    #Check that the values in the mass columns are numeric
    if not all ( #if not all columns in the mass_columns dictionaryy are numeric raise type error
        (pd.api.types.is_numeric_dtype(df[mass])) for mass in mass_columns): 
            raise TypeError("Body mass columns must contain numeric values")
    
    return df

#Function to reshape the data 
def reshape_data(df):

    #pivot the data set into a longer format
    long_data = pd.melt(
        df,
        id_vars=['individual', 'treatment'], #treatment also needs to be kept the same
        value_vars=['mass_day0', 'mass_day7', 'mass_day14', 'mass_day21'],
        var_name="days",
        value_name = 'mass_mg',
        #ignore_index=True
    )

    #replace mass_day with nothing so the column values only have the integer day
    long_data['days'] = long_data['days'].str.replace('mass_day', '', regex=False)

    return long_data

#Function to clean the data
def clean_data(df):

    #Filter for treaments 
    df = df[df['treatment'].isin(treatments)]

    #Remove those with the 'high' treatment
    df = df[df['treatment'] != "high"]

    #Filter for measurement_days in days
    df = df[df['days'].isin(measurement_days)]

    #Filter for nas in mass_mg
    df = df[df['mass_mg'].notna()]

    #Filter for mass greater than zero 
    df = df[df['mass_mg'] > 0 ]

    #arrange the table
    df = df.sort_values(
        ['treatment', 'individual', 'days']
    ).reset_index(drop=True)

    return df

#Function to Summarise the data 
def calculate_summary(df):

    summary = (
        df.groupby(['treatment', 'days'])
        .agg(
            mean_mass=('mass_mg', 'mean'),
            sd_mass=('mass_mg', 'std'),
            n=('mass_mg', 'count')
        )
        .reset_index()
    )

    #column for SEM
    summary['sem'] = (
        summary["sd_mass"] / np.sqrt(summary['n'])
    )

    return summary

#Calculate the growth of the plants 
def calculate_growth(df):

    #filter for 0 and 21
    growth_data = df[df['days'].isin(["0", "21"])]

    #Pivot the growth data wider 
    growth_data= growth_data.pivot(
        index=('individual', 'treatment'),
        columns = "days",
        values="mass_mg", 
    ).reset_index()

    #Remove colum names and add new ones
    growth_data.columns.name = None
    growth_data = growth_data.rename(columns={0.0: "day0", 21.0: "day21"})

    #create a new column for "precentage growth" using assign() - mutate equivalent
    growth_data["difference"] = growth_data["21"] - growth_data["0"]
    growth_data["diff/day0"] = growth_data["difference"]/growth_data["0"]
    growth_data["percentage_growth"] = growth_data["diff/day0"] * 100

    #sort values
    growth_data = growth_data.sort_values(['treatment', 'individual']).reset_index(drop=True)

    return growth_data

#Function to summarise data from the growth dataframe
def summarise_growth(df):

    growth_summary = (
        df.groupby(['treatment'])
        .agg(
            mean_growth=('percentage_growth', 'mean'),
            sd_growth=('percentage_growth', 'std'),
            n=('percentage_growth', 'count')
        )
        .reset_index()
    )
    #column for SEM
    growth_summary['sem'] = (
        growth_summary["sd_growth"] / np.sqrt(growth_summary['n'])
        )
    return growth_summary
#Reshape summary function
def reshape_summary(summary):

    #select columns in summary
    mean_data = summary[["treatment", "days", "mean_mass"]]

    #pivot the mean_data wide
    wide_summary = mean_data.pivot(
        index = 'days',
        columns = 'treatment', 
        values = 'mean_mass'
    ).reset_index()

    #sort by day
    wide_summary = wide_summary.sort_values(by='days').reset_index(drop=True)

    #remove the columns with high treatment values 
    wide_summary = wide_summary.drop(
        columns = ['High'], #looking for columns labelled high
        errors = 'coerce'
    ).reset_index(drop=True)
    #Transpose wide summary
    transposed = wide_summary.set_index('days').T
    #back to data frame
    transposed = pd.DataFrame(transposed)
    #change the column names
    transposed.columns = [
        f"day{day}" #what to change into
        for day in transposed.columns #Use the days in the transposed columns 
    ]
    #give the rows new names with the index being treatment
    transposed = transposed.reset_index().rename(columns={'index':'treatment'})
    #return as dictionary
    return{
        "wide" : wide_summary,
        "transposed": transposed
    }

#function to export the results
def export_results(long_data, summary, growth_data, growth_summary, wide, transposed):
    #long data
    long_data.to_csv(output_long, index = False)

    #summary
    summary.to_csv(output_summary, index = False)

    #Growth_data
    growth_data.to_csv(output_growth, index = False)

    #Growth summary
    growth_summary.to_csv(output_growth_summary, index = False)

    #Reshaped wide
    wide.to_csv(output_wide, index = False)

    #Reshaped transposed
    transposed.to_csv(output_transposed, index = False)

    print("All results exported successfully. \n")

    return

#Running the script based on main function improvement 
def main(input_csv):
    df = load_data(input_csv)

    long_data = reshape_data(df)

    long_data = clean_data(long_data)

    summary = calculate_summary(long_data)

    growth_data = calculate_growth(long_data)

    growth_summary = summarise_growth(growth_data)

    reshaped = reshape_summary(summary)
    #extra
    results = export_results(long_data, summary, growth_summary, growth_data, reshaped['wide'], reshaped['transposed'])

    print("\nBody mass summary\n")
    print(summary)

    print("\nPercentage growth summary\n")
    print(growth_summary)
#Running the script
if __name__ == '__main__':
    main(input_csv)