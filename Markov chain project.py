import yfinance as yf
import pandas as pd
import numpy as np
from datetime import datetime, timedelta

df = yf.download("HBL.KA", start="2020-01-01")
# Ensure index is in datetime format and sorted chronologically
df.index = pd.to_datetime(df.index)
df = df.sort_index()
print(df.head())


# STATE
df['Return'] = df['Close'].pct_change()
def get_state(r):
    if r > 0.01:
        return "Increase"
    elif r < 0.01:
        return "Decrease"
    else:
        return "Same"

df['State'] = df['Return'].apply(get_state)
df = df.dropna()

# TRANSITION MATRIX
transition_matrix = pd.crosstab(df['State'].shift(1), df['State'], normalize='index')
print("Transition Matrix/m",transition_matrix)

# INPUT DATE
from datetime import datetime
target_date = datetime.strptime(input("Enter date (YYYY-MM-DD): "),"%Y-%m-%d" )
from datetime import timedelta
next_day = target_date + timedelta(days=1)


# PREDICTION

if target_date in df.index:
    current_state = df.loc[target_date, 'State'].values[0]
    probs = transition_matrix.loc[current_state]
    predicted_state = probs.idxmax()

    print(f"\nTransition Probabilities from {current_state}:")
    print(probs)
    prediction_day = target_date + timedelta(days=1)
    print("\nFINAL PREDICTION FOR ",next_day.date(),":")
    print(predicted_state)
else:
    print("No data available for this specific date in the dataset.")


# VERIFICATION

if next_day in df.index:
    actual_state = df.loc[next_day, 'State'].values[0]
    print("VERIFICATION :")
    print("Predicted State :", predicted_state)
    print("Actual State :", actual_state)

    if isinstance(actual_state, pd.Series):
        actual_state = actual_state.values[0]

    if predicted_state == actual_state:
        print("Prediction CORRECT ")
    else:
        print("Prediction WRONG")

