#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)

source("translations/helpers.R")
source("translations/explanations.R")
source("translations/interface.R")
source("R/import_api_temperature.R")



ui <- page_fillable(
  includeCSS("www/styles.css"),
  
  # Loading overlay
  div(
    id = "loading_overlay",
    class = "loading-overlay",
    
    div(
      class = "loading-content",
      
      img(
        src = "loading.gif",
        class = "loading-gif"
      ),
      
      h4("Loading diagrams...")
    )
  ),
  
  div(
    class = "app-header",
    
    div(
      class = "app-title",
      
      div(
        style = "display: flex; align-items: center; gap: 6px;",
        
        textOutput("app_title"),
        info_button("info_general")
      )
    ),
    
    div(
      class = "header-actions",
      
      style = "display: flex; align-items: center; gap: 6px;",
      
      radioButtons(
        inputId = "setting_language",
        label = NULL,
        choices = c(
          "DE" = "de",
          "EN" = "en",
          "IT" = "it"
        ),
        selected = "de",
        inline = TRUE
      ),
      
        
        
      # Settings button
        actionButton(
          inputId = "btn_settings",
          label = NULL,
          icon = icon("gear"),
          class = "btn btn-outline-secondary"
        ),
      info_button("info_settings")
    )
  ),
  
  # prediction phenological stages handling
  div(
    class = "app-content",
    
    # table of predictions
    div(
      class = "left-panel",
      
      # date of prediction
      div(
        class = "date-controls",
        
        div(
          class = "date-input-container",
          
          dateInput(
            inputId = "input_date",
            label = textOutput("date_input_label", inline = TRUE),
            value = Sys.Date(),
            format = "dd.mm.yyyy"
          )
        ),
        
        textOutput("output_effective_date"),
        
        div(
          class = "icon-buttons",
          
          # Refresh data
          actionButton(
            inputId = "btn_previous",
            label = NULL,
            icon = icon("arrow-rotate-left"),
            class = "btn btn-outline-secondary",
            title = "Refresh data"
          ),
        ),
        
        div(
          style = "display: flex; align-items: center; gap: 6px; align-self: center; margin-top: 15px;",
          info_button("info_dataselect")
        )
      ),
      
      div(
        class = "table-container",
        
        div(
          style = "display: flex; align-items: center; gap: 6px;",
          
          h4(textOutput("data_header", inline = TRUE)),
          info_button("info_phenological_stages")
        ),
        
        # Prediction of phenological dates
        div(
          class = "table-placeholder",
          tableOutput("subsequent_stages_table")
        )
      ),
      
      # bloom date prediction interval
      div(
        class = "full-bloom-container",
        
        div(
          class = "full-bloom-header",
          
          h4(textOutput("full_bloom_header", inline = TRUE)),
          info_button("info_bloom_date")
        ),

        div(
          class = "date-range-container",
          
          div(
            class = "range-date",
            span(
              class = "range-date-label",
              textOutput("confidence_interval_label", inline = TRUE)
            ),
            textOutput("output_confidence_range")
          ),
          
          div(
            class = "range-date",
            span(
              class = "range-date-label",
              textOutput("confidence_interval_between", inline = TRUE)
            ),
            textOutput("bloom_early_date", inline = TRUE)
          ),
          
          div(
            class = "range-date",
            span(
              class = "range-date-label",
              textOutput("confidence_interval_and", inline = TRUE)
            ),
            textOutput("bloom_late_date", inline = TRUE)
          )
        )
      )
    ),
    
    # temperature data handling
    div(
      class = "right-panel",
      
      div(
        class = "chart-container",
        
        div(
          style = "display: flex; align-items: center; gap: 6px;",
          
          h4(textOutput("temperature_header", inline = TRUE)),
          info_button("info_temperature_plot")
        ),
        
        div(
          class = "chart-box",
          
          # temperature plot
          plotOutput(
            outputId = "temperature_plot",
            width = "100%",
            height = "100%"
          )
        )
      ),
      
      # confidence interval
      
      div(
        class = "slider-container",
        
        div(
          
          style = "display: flex; align-items: center; gap: 6px;",
        
          h4(textOutput("percentiles_header", inline = TRUE)),
          
          info_button("info_percentiles")
          
        ),
        
        sliderInput(
          inputId = "input_range",
          label = NULL,
          min = 0,
          max = 100,
          value = c(25, 75),
          step = 1,
          width = "100%"
        )
      ),
    )
  ),
  
  
  tags$script(HTML("
  var plotLoading = false;

  // Show the overlay when the plot is invalidated
  $(document).on('shiny:outputinvalidated', function(event) {
    if (event.name === 'temperature_plot') {
      plotLoading = true;

      $('#loading_overlay')
        .stop(true, true)
        .css('display', 'flex');
    }
  });

  // Hide the overlay when the plot receives its new value
  $(document).on('shiny:value', function(event) {
    if (event.name === 'temperature_plot' && plotLoading) {
      plotLoading = false;

      $('#loading_overlay')
        .stop(true, true)
        .fadeOut(300);
    }
  });

  // Hide the overlay if an error occurs
  $(document).on('shiny:error', function(event) {
    if (event.name === 'temperature_plot') {
      plotLoading = false;

      $('#loading_overlay')
        .stop(true, true)
        .fadeOut(300);
    }
  });
"))
  
  
)




