# Package setup ---------------------------------------------------------------

# Install required packages:
# install.packages("pak")
# pak::pak("surveydown-dev/surveydown") # Development version from GitHub

# Load packages
library(surveydown)
library(dplyr)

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

  on_results_page <- function() {
    identical(sd_value("current_page"), "end")
  }
  
  total_score <- sd_reactive("total_score", {
    if (!on_results_page()) return(NA_real_)
    needed <- c("ES1","ES2","ES3","ES4","ES5","ES6","ES7",
                "PI1","PI2","PI3","PI4","PI5","PI6","PI7",
                "CO1","CO2","CO3","CO4","CO5","CO6","CO7")
    if (!all(sapply(needed, sd_is_answered))) return(NA_real_)
    
    vals <- c(
      sd_value("ES1"), sd_value("ES2"), sd_value("ES3"), sd_value("ES4"), sd_value("ES5"), sd_value("ES6"), sd_value("ES7"), sd_value("PI1"), sd_value("PI2"), sd_value("PI3"), sd_value("PI4"), sd_value("PI5"), sd_value("PI6"), sd_value("PI7"), sd_value("CO1"), sd_value("CO2"), sd_value("CO3"), sd_value("CO4"), sd_value("CO5"), sd_value("CO6"), sd_value("CO7")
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
    if (!on_results_page()) return(NA_real_)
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
    if (!on_results_page()) return(NA_real_)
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
    if (!on_results_page()) return(NA_real_)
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

  
  # Normative scores
  total_z <- sd_reactive("total_z", {
    if (!on_results_page()) return(NA_real_)
    ztot <- as.numeric(total_score())  # Diego edit: added parenthesis
    if (is.na(ztot)) return(NA_real_)
    round(((((ztot - 3.304039)/.6813927)*15)+100),0)         
  })
  
  ES_z <- sd_reactive("ES_z", {
    if (!on_results_page()) return(NA_real_)
    zES <- as.numeric(ES_score())  # Diego edit: added parenthesis
    if (is.na(zES)) return(NA_real_)
    round(((((zES - 3.682412)/.5434064)*15)+100),0)         
  })
  
  PI_z <- sd_reactive("PI_z", {
    if (!on_results_page()) return(NA_real_)
    zPI <- as.numeric(PI_score())  # Diego edit: added parenthesis
    if (is.na(zPI)) return(NA_real_)
    round(((((zPI - 3.356682)/.9057051)*15)+100),0)         
  })
  
  CO_z <- sd_reactive("CO_z", {
    if (!on_results_page()) return(NA_real_)
    zCO <- as.numeric(CO_score())  # Diego edit: added parenthesis
    if (is.na(zCO)) return(NA_real_)
    round(((((zCO - 2.872888)/.8503998)*15)+100),0)         
  })
  
  library(ggridges)
  library(ggplot2)
  library(tidyr)
  
  norms <- read.csv("norms.csv")[,-1]
  norms$ES <- rowMeans(norms[1:7], na.rm=TRUE)  ## m=3.682412; s=.5434064
  norms$PI <- rowMeans(norms[8:14], na.rm=TRUE)  ## m=3.356682; s=.9057051
  norms$CO <- rowMeans(norms[15:21], na.rm=TRUE)  ## m=2.872888; s=.8503998
  norms$total <- rowMeans(norms[1:21], na.rm=TRUE)  ## m=3.304039; s=.6813927
  normslong <- tidyr::gather(norms, component, rating, ES:CO, factor_key=TRUE)
  
output$score_plot <- renderPlot({
  ggplot(norms, aes(x=total)) +
    geom_density(fill="#0b2f55", alpha = 0.5) +
    geom_vline(xintercept = 2.5, linetype = "dotted", color="darkgray") +
    geom_vline(xintercept = 3.5, linetype = "dotted", color="darkgray") + 
    geom_vline(xintercept = as.numeric(total_score()), linetype = "solid", linewidth = 3, color="#F1F") +  # Diego edit: added parenthesis 
    scale_x_continuous(breaks=c(1.5, 2.5, 3.5, 4.5), labels = c("low", "below average", "above average", "high"), limits=c(1,6)) +
    labs(x="",y="") +
    theme(   
      axis.title.y = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank())
})  
  


# -------------------------------------------------------
# REACTIVE SCORE TILE VISUALIZATION
# -------------------------------------------------------

output$score_tiles <- renderPlot({
  
  # Retrieve standardized scores from existing reactives
  scores <- c(
    ES_z(),
    PI_z(),
    CO_z()
  )
  
  # Do not display until all scores are available
  req(all(is.finite(scores)))
  
  # Create data frame
  tile_data <- data.frame(
    dimension = c(
      "Efficiency-Seeking",
      "Pragmatic Integrator",
      "Collaborative Optimizer"
    ),
    score = scores,
    x = 1:3,
    y = 1
  )
  
  # Identify highest score
  max_score <- max(tile_data$score)
  
  tile_data <- tile_data %>%
    mutate(
      highest = score == max_score,
      
      # Highlight highest dimension
      fill_color = ifelse(
        highest,
        "#D5F3ED",  # Light teal
        "#F1F3F5"   # Light gray
      ),
      
      border_color = ifelse(
        highest,
        "#007F73",  # Dark teal
        "#C9CED3"   # Gray
      ),
      
      score_color = ifelse(
        highest,
        "#00695C",
        "#333333"
      ),
      
      label = ifelse(
        highest,
        "YOUR HIGHEST DIMENSION",
        ""
      )
    )
  
  # -------------------------------------------------------
  # CREATE PLOT
  # -------------------------------------------------------
  
  ggplot(tile_data, aes(x = x, y = y)) +
    
    # Tile backgrounds
    geom_tile(
      aes(
        fill = fill_color,
        color = border_color
      ),
      width = 0.92,
      height = 0.85,
      linewidth = 1.5
    ) +
    
    scale_fill_identity() +
    scale_color_identity() +
    
    # Dimension names
    geom_text(
      aes(
        y = 1.23,
        label = dimension
      ),
      size = 4.2,
      fontface = "bold",
      color = "#263238"
    ) +
    
    # Individual scores
    geom_text(
      aes(
        y = 1.02,
        label = score,
        color = score_color
      ),
      size = 11,
      fontface = "bold"
    ) +
    
    # Highest dimension label
    geom_text(
      aes(
        y = 0.78,
        label = label
      ),
      size = 3.1,
      fontface = "bold",
      color = "#007F73"
    ) +
    
    scale_color_identity() +
    
    # Plot boundaries
    coord_cartesian(
      xlim = c(0.45, 3.55),
      ylim = c(0.50, 1.50),
      expand = FALSE
    ) +
    
    # Titles
    labs(
      title = "Your Individual Profile",
      subtitle = "Your scores across three dimensions",
      caption = "Standardized scores: Mean = 100, SD = 15"
    ) +
    
    theme_void() +
    
    theme(
      plot.title = element_text(
        size = 19,
        face = "bold",
        color = "#263238",
        hjust = 0.5,
        margin = margin(b = 8)
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = "#607D8B",
        hjust = 0.5,
        margin = margin(b = 20)
      ),
      
      plot.caption = element_text(
        size = 9,
        color = "#757575",
        hjust = 0.5,
        margin = margin(t = 15)
      ),
      
      plot.margin = margin(15, 15, 15, 15)
    )
  
}, width = 1050, height = 360, res = 120)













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
