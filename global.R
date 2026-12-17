# Settings shared by ui.R and server.R (Shiny sources this file first) and by
# static/prep_static_data.R.

# The election year the app shows. data/voter_district_data.rds holds every
# year the pipeline has run; data/house_legislators.csv should list the House
# members elected that year.
app_year <- 2026
