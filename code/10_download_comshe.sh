#!/bin/bash

# Starting date
start_date="2021-01-04"
# Specify the end date (e.g., the current date or any other specific end date)
end_date="2021-06-28"

# Base URL (without the date part)
base_url="https://st-download.ebird.org/v1/fetch?objKey=2021/comshe/web_download/weekly/comshe_abundance_median_"

# API key (keep this part safe and replace with your actual key)
api_key="jcmio45l3v71"

# Species name (you can change this or make it dynamic if necessary)
species="comshe"

# Specify the location to save the files
save_location="/Users/vjx485/Downloads/comshe/"  # Replace with your actual full path

# Convert start and end dates to timestamps for comparison
start_timestamp=$(date -j -f "%Y-%m-%d" "$start_date" +%s)
end_timestamp=$(date -j -f "%Y-%m-%d" "$end_date" +%s)

# Loop through each week from start_date to end_date
current_timestamp=$start_timestamp

while [ $current_timestamp -le $end_timestamp ]; do
    # Convert the timestamp back to a formatted date
    current_date=$(date -j -v +$((current_timestamp / 86400))d -f "%s" $current_timestamp +"%Y-%m-%d")

    # Format current date for the file URL and file name
    formatted_date=$(date -j -f "%s" $current_timestamp +"%Y-%m-%d")
    
    # Construct the full URL
    url="${base_url}${formatted_date}.tif&key=${api_key}"
    
    # Construct the file path for saving
    file_path="${save_location}${species}_abundance_median_${formatted_date}.tif"
    
    # Download the file using curl and save with the species and date in the filename
    echo "Downloading ${species}_abundance_median_${formatted_date}.tif ..."
    curl -o "$file_path" "$url"

    # Increment the timestamp by one week (604800 seconds = 7 days)
    current_timestamp=$((current_timestamp + 604800))
done

echo "Download complete!"
