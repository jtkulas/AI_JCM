# Package setup ---------------------------------------------------------------

# Install required packages:
# install.packages("pak")
# pak::pak("surveydown-dev/surveydown") # Development version from GitHub

# Load packages
library(surveydown)

# Database setup --------------------------------------------------------------
#
# Details at: https://surveydown.org/docs/storing-data
#
# surveydown stores data on any PostgreSQL database. We recommend
# https://supabase.com/ for a free and easy to use service.
#
# Once you have your database ready, run the following function to store your
# database configuration parameters in a local .env file:
#
# sd_db_config()
#
# Once your parameters are stored, you are ready to connect to your database.
# For this demo, we set ignore = TRUE in the following code, which will ignore
# the connection settings and won't attempt to connect to the database. This is
# helpful if you don't want to record testing data in the database table while
# doing local testing. Once you're ready to collect survey responses, set
# ignore = FALSE or just delete this argument.

db <- sd_db_connect()

# UI setup --------------------------------------------------------------------

ui <- sd_ui()

# Server setup ----------------------------------------------------------------

server <- function(input, output, session) {
  # Define any conditional skip logic here (skip to page if a condition is true)
  sd_skip_if()

  #######################################################
  #######################################################
  #######################################################
  #######################################################
#######################################################
  ## "total_score" reading in as ES value (12/14/26)
  ## missing ok
  #######################################################
  #######################################################
  #######################################################
  #######################################################
  #######################################################
  #######################################################
  
  total_score <- sd_reactive("total_score", {  
    vals <- c(
      sd_value("ES1"), sd_value("ES2"), sd_value("ES3"), sd_value("ES4"),
      sd_value("ES5"), sd_value("ES6"), sd_value("ES7"),
      sd_value("PI1"), sd_value("PI2"), sd_value("PI3"), sd_value("PI4"),
      sd_value("PI5"), sd_value("PI6"), sd_value("PI7"),
      sd_value("CO1"), sd_value("CO2"), sd_value("CO3"), sd_value("CO4"),
      sd_value("CO5"), sd_value("CO6"), sd_value("CO7")
    )
    
    vals <- vapply(vals, function(x) {
      if (is.null(x) || length(x) == 0) return(NA_real_)
      num <- suppressWarnings(as.numeric(x))
      if (is.na(num)) NA_real_ else num
    }, numeric(1))
    
    if (all(is.na(vals))) {
      NA_real_
    } else {
      mean(vals, na.rm = TRUE)
    }
  }, blank_na = FALSE)

  ES_score <- sd_reactive("ES_score", {
    vals2 <- c(
      sd_value("ES1"), sd_value("ES2"), sd_value("ES3"), sd_value("ES4"),
      sd_value("ES5"), sd_value("ES6"), sd_value("ES7")
    )

    vals2 <- vapply(vals2, function(x) {
      if (is.null(x) || length(x) == 0) return(NA_real_)
      num <- suppressWarnings(as.numeric(x))
      if (is.na(num)) NA_real_ else num
    }, numeric(1))
    
    if (all(is.na(vals2))) {
      NA_real_
    } else {
      mean(vals2, na.rm = TRUE)
    }
  }, blank_na = FALSE)
  
        
  PI_score <- sd_reactive("PI_score", {
    vals3 <- c(
      sd_value("PI1"), sd_value("PI2"), sd_value("PI3"), sd_value("PI4"),
      sd_value("PI5"), sd_value("PI6"), sd_value("PI7")
    )

    vals3 <- vapply(vals3, function(x) {
      if (is.null(x) || length(x) == 0) return(NA_real_)
      num <- suppressWarnings(as.numeric(x))
      if (is.na(num)) NA_real_ else num
    }, numeric(1))
    
    if (all(is.na(vals3))) {
      NA_real_
    } else {
      mean(vals3, na.rm = TRUE)
    }
  }, blank_na = FALSE)
  
  CO_score <- sd_reactive("CO_score", {
    vals4 <- c(
      sd_value("CO1"), sd_value("CO2"), sd_value("CO3"), sd_value("CO4"),
      sd_value("CO5"), sd_value("CO6"), sd_value("CO7")
    )
    
    vals4 <- vapply(vals4, function(x) {
      if (is.null(x) || length(x) == 0) return(NA_real_)
      num <- suppressWarnings(as.numeric(x))
      if (is.na(num)) NA_real_ else num
    }, numeric(1))
    
    if (all(is.na(vals4))) {
      NA_real_
    } else {
      mean(vals4, na.rm = TRUE)
    }
  }, blank_na = FALSE) 

  
  #Limit the number of choices to 2, and if more, provide an error message
  sd_stop_if( length(sd_value("race")) > 2 ~ "Please select no more than 2 options on the race/ethnic group question." )
#  sd_stop_if( sd_value("age") < 18 | ( sd_value("age") > 101) ~ "Please enter a value between 18 and 100 for the age variable." )
  # Define any conditional display logic here (show a question if a condition is true)
  
  sd_show_if(
    sd_value("gender") == "other" ~ "gender_other"
  )

  # Run surveydown server and define database
  sd_server(db = db)
}

# Launch the app
shiny::shinyApp(ui = ui, server = server)
