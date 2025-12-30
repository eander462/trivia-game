# Launch Trivia app to shiny.io
pacman::p_load(rsconnect)


# Get credentials from shinyapps.io > Account > Tokens
rsconnect::setAccountInfo(
  name = Sys.getenv("SHINYAPPS_NAME"),
  token = Sys.getenv("SHINYAPPS_TOKEN"),
  secret = Sys.getenv("SHINYAPPS_SECRET")
)

rsconnect::deployApp()
