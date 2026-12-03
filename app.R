### MM961 Coursework ----------------------------------------------------------

# Packages
library(shiny)
library(dplyr)
library(ggplot2)
library(nortest)
library(shinydashboard)
library(shinycssloaders) 
library(ggiraph)

# Background colour changes:
#  Sidebar/panels : #E8A0B4 -> #D03E6C (was too light with either text colour)
#  Background : #FFF8EE -> FFF9F0 (was just slightly too dark with green text)
#  Button background : #F2B705 -> #967103 (was too light)

### Functions -----------------------------------------------------------------

# Results needing investigation
flag_points <- function(values, run_threshold = 70, run_length = 3, single_threshold = 140) {
  if (!is.numeric(values)) stop("`values` must be a numeric vector.")
  if (anyNA(values)) stop("`values` contains missing values")
  above <- values > run_threshold
  runs <- rle(above)
  in_long_run <- rep(runs$values & runs$lengths >= run_length, runs$lengths)
  in_long_run | values > single_threshold
}

# Anderson-Darling test p-value
ad_pvalue <- function(values) {
  nortest::ad.test(values)$p.value
}

### UI ------------------------------------------------------------------------

ui <- dashboardPage(
  
  title="Residue Explorer - ThinTin Toy Traders",
  
  dashboardHeader(title=""),
  
  dashboardSidebar(
    sidebarMenu(
      sliderInput("scale", label="Font Scale", min=1, max=2, value=1, step=0.2),
      fileInput("file", label="Select a CSV File", accept=".csv"),
      uiOutput("inputs")
    )
  ),
  
  dashboardBody(
    # Style
    tags$html(lang="en"),
    tags$head(
      tags$title("Antenatal Risk Explorer - Westburn General Hospital"),
      tags$style(
        HTML(paste0("
          h1 {font-family: 'Nunito';}
          h2 {font-family: 'Nunito';}
          h3 {font-family: 'Nunito';}
          div {font-family: 'Nunito';}
          .skin-blue .main-header .logo, .skin-blue .main-header .logo:hover, .skin-blue .main-header .navbar {
            background-color: #2F7F7B;
          }
          .sidebar-toggle {
            display: none;
          }
          .skin-blue .main-sidebar {
            background-color: #D03E6C;
          }
          .skin-blue .sidebar {
            color: white;
          }
          .content-wrapper {
            background-color: #FFF9F0;
            color: #2F7F7B;
          }
          .content-wrapper {
            background-color: #FFF9F0;
            color: #2F7F7B;
          }
          .output-panel {
            background-color: #D03E6C;
            padding: 10px 15px;
            color: white;
          }
          .table {
            width: 100% !important;
          }
          .btn {
            background-color: #967103;
            color: white;
          }
          #down {
            color: white;
          }
          #down:hover {
            color: black;
          }
          .progress-bar {
            background-color:#2F7F7B !important;
          }
        "))
      )
    ),
    uiOutput("fontStyle"), 
    
    # Body content
    h1("Residue Explorer"),
    p("Use the left sidepanel to upload a CSV. Once uploaded, a product and date range can also be selected, 
       along with thresholds for flagging variables. PNGs of rendered plots can be downloaded by clicking the 
       download icon in the top right corner of the plots. The 'Results over Time' column includes a button for
       deleting selected points. Use the buttons on the sidepanel to restore deleted points or to download the
       data with deleted points removed."),
    br(),
    fluidRow(
      column(
        6, 
        style="border-right: 3px solid black;",
        h2("Results over Time"),
        textOutput("text1a"),
        girafeOutput("plot1") %>% withSpinner(caption="Loading...", color="#2F7F7B"),
        textOutput("text1b"),
        h2("Selected point"),
        uiOutput("tablePanel")
      ),
      column(
        6, 
        h2("Distribution of Positive Results"),
        textOutput("text2"),
        girafeOutput("plot2") %>% withSpinner(caption="Loading...", color="#2F7F7B"),
        textOutput("text3"),
        h2("Anderson-Darling Test"),
        textOutput("text4")
      )
    )
    
  )
  
)

### Server --------------------------------------------------------------------

server <- function(input, output) {
  
  ## Reactive font size
  # CSS code
  output$fontStyle <- renderUI({
    tagList(
      tags$head(
        tags$style(
          HTML(paste0("
          .skin-blue .main-sidebar, .content-wrapper, .btn, .shiny-input-number {
            font-size: ", 14*input$scale, "px;
          }
          .irs-grid-text {
            font-size: ", 10*input$scale, "px;
          }
          .datepicker-days {
            font-size: ", 14*input$scale, "px !important;
          }
        "))
        )
      )
    )
  })
  
  ## Main inputs
  # Open selected CSV file, convert date to date type, add row numbers
  data0 <- reactive({
    if (isTruthy(input$file)) {
      read.csv(file=input$file$datapath) %>% 
        mutate(ID=row_number(), Date=as.Date(date))
    }
  })
  
  # Display input options once CSV selected
  output$inputs <- renderUI({
    if (isTruthy(data0()) && ncol(data0() %>% select(-any_of(c("Date"))))>0) {
      tagList(
        selectInput("toy", "Select a Product", choices=NULL),
        dateRangeInput("date", "Select a Date Range", min=min(data0()$Date), max=max(data0()$Date), 
                       start=min(data0()$Date), end=max(data0()$Date)),
        numericInput("max1", "Flag Threshold", min=0, value=140, step=5),
        numericInput("max2", "Consecutive Flag Threshold", min=0, value=70, step=5),
        numericInput("con", "Count for Consecutive Flag", min=1, value=3, step=1),
        actionButton("restore", "Restore Deleted Points"),
        div(style="position:relative; left:calc(6.5%);", downloadButton("down", "Download as CSV"))
      )
    }
  })
  
  # Update product options from CSV file
  observe({
    if (isTruthy(data0())) {
      updateSelectInput(inputId="toy", 
                        choices=colnames(data0() %>% select(-any_of(c("date", "Date", "ID")))))
    }
  })
  
  # Filtered data
  data1 <- reactive({
    if (isTruthy(input$toy) && isTruthy(data0) && input$toy %in% colnames(data0())) {
      # Get data, rename selected variable, filter out NA/deleted entries
      data1 <- data0() %>% 
        mutate(!!input$toy:=case_when(ID %in% deleted$a~NA, 
                                      TRUE~.data[[input$toy]])) %>%
        rename(Value=input$toy) %>% 
        filter(!is.na(Value), Date>=input$date[1], Date<=input$date[2]) %>%
        select(ID, Date, Value) 
      # Add flag if above limit
      cbind(data1, data.frame("Flagged"=flag_points(data1$Value, single_threshold=input$max1, run_threshold=input$max2, run_length=input$con))) %>%
        mutate(Flagged=factor(case_when(Flagged==TRUE~"Yes", Flagged==FALSE~"No"), levels=c("Yes", "No")))
    }
  })
  
  # Positive filtered data
  data2 <- reactive({
    if (isTruthy(data1())) {
      data1() %>% filter(Value>0)
    }
  })
  
  # Delete/restore points
  deleted <- reactiveValues()
  
  observeEvent(input$delete, {
    deleted$a <- c(deleted$a, input$plot1_selected)
  })
  
  observeEvent(input$restore, {
    deleted$a <- NULL
  })
  
  # Download data
  output$down <- downloadHandler(
    filename <- function() {
      "data.csv"
    },
      content <- function(con) {
      write.csv(data0() %>% 
                  mutate(!!input$toy:=case_when(ID %in% deleted$a~NA, 
                                                TRUE~.data[[input$toy]])) %>%
                  select(-any_of(c("ID", "Date"))), 
                con, row.names=FALSE)
    }
  )
  
  # Revert inputs if out of range
  observe({
    if (isTruthy(input$max1) && input$max1<1) updateNumericInput(inputId="max1", value=1)
    if (isTruthy(input$max2) && input$max2<1) updateNumericInput(inputId="max2", value=1)
    if (isTruthy(input$con) && input$con<1) {
      updateNumericInput(inputId="con", value=1)
    } else if (isTruthy(input$con) && input$con!=round(input$con)) updateNumericInput(inputId="con", value=round(input$con))
    if (isTruthy(input$date[1]) && isTruthy(input$date[1]) && input$date[1]>input$date[2]) updateDateRangeInput(inputId="date", start=min(data0()$Date), end=max(data0()$Date))
  })
  
  ### First column
  
  ## Text: description
  output$text1a <- renderText({
    if (isTruthy(data1()) && nrow(data1())>0) {
      "Scatter plot of residue (micrograms per part) against date by flagged status. Hover over a point to provide more information, or select it to populate the table. If points 
       are too clustered, use the magnifying glass tool in the top right corner of the plot to zoom 
       into any sections of interest. Use the adjacent reset button to return to the original view.
       Selected points can be deleted using the 'Delete' button."
    } else if (isTruthy(data1())) {
      "Note: no points in CSV to plot."
    } else {
      "Note: no CSV file currently selected."
    }
  })
  
  ## Plot: scatter
  output$plot1 <- renderGirafe({
    if (isTruthy(data1()) && isTruthy(input$toy) && nrow(data1())>0) {
      
      # Produce ggplot object
      plot1 <- data1() %>% 
        ggplot(aes(x=Date, y=Value)) + 
        geom_point_interactive(aes(tooltip=paste0("ID: ", ID, "\n Date: ", Date, "\n Residue: ", Value), data_id=ID, colour=Flagged, shape=Flagged), size=2) + 
        geom_hline(yintercept=input$max1, linetype=2) +
        geom_hline(yintercept=input$max2, linetype=2) +
        scale_color_manual(values=c("Yes"="#D62728", "No"="#2CA02C")) +
        scale_shape_manual(values=c("Yes"=15, "No"=16)) +
        labs(x="Date", y="Residue (micrograms p. p.)") +
        theme_bw() +
        theme(plot.background=element_rect(fill="#D03E6C"), 
              text=element_text(color="white", family="Nunito", size=10*input$scale),
              axis.text=element_text(color="white"),
              legend.title=element_text(color="#2F7F7B"),
              legend.text=element_text(color="#2F7F7B"),
              legend.background=element_rect(color="black", linewidth=.2))
    
      # Create interactive plot from object, set options
      girafe(ggobj=plot1, width_svg=8, height_svg=4,
             desc="Scatter plot of residue (micrograms per part) against date by flagged status",
             options=list(opts_tooltip(css=paste0("background:black;color:white;padding:6px 8px;border-radius:4px;font-size:", 15*input$scale, "px;")),
                          opts_zoom(max=5),
                          opts_hover(css="fill:#F2B705;stroke:black;stroke-width:2px;"),
                          opts_hover_inv(css = "opacity:0.6;"),
                          opts_selection(type="single", css="stroke:black;"),
                          opts_selection_inv(css = "opacity:0.25;"),
                          opts_toolbar(hidden=c("fullscreen", "zoom_onoff"))))
    }
  })
  
  ## Text: flagged points
  output$text1b <- renderText({
    if (isTruthy(data1()) && nrow(data1() %>% filter(Flagged=="Yes"))>0) {
      flagged <- (data1() %>% filter(Flagged=="Yes"))$ID
      if (length(flagged)>1) {
        t1 <- flagged[1]
        for (i in 2:length(flagged)) {
          if (i!=length(flagged)) t1 <- paste0(t1, ", ", flagged[i])
          else t1 <- paste0(t1, " and ", flagged[i])
        }
        paste0("Note: Values with IDs ", t1, " have been flagged as above the thresholds.")
      } else if (length(flagged)==1) {
        paste0("Note: Value with ID ", flagged, " has been flagged as above the thresholds.")
      }
    } else if (isTruthy(data1())) {
      "Note: No values have been flagged as above the thresholds."
    }
  })
  
  ## Table panel
  # Hide if product is changed
  observeEvent(input$toy, {
    output$tablePanel <- renderUI({
      tagList(
        p("Note: no point selected.")
      )
    })
  })
  
  # Hide if point is deleted
  observeEvent(input$delete, {
    output$tablePanel <- renderUI({
      tagList(
        p("Note: no point selected.")
      )
    })
  })
  
  # Hide if point is deselected
  observeEvent(input$plot1_selected, {
    if (is.null(input$plot1_selected)) {
      output$tablePanel <- renderUI({
        tagList(
          p("Note: no point selected.")
        )
      })
    }
  }, ignoreNULL=FALSE)
  
  # Show if a point is selected
  observeEvent(input$plot1_selected, {
    output$tablePanel <- renderUI({
      tagList(
        div(
          class="output-panel",
          tableOutput("table1"),
          actionButton("delete", "Delete")
        )
      )
    })
  })
  
  ## Table: selected point
  output$table1 <- renderTable({
    if (isTruthy(data1())) {
      data1() %>% filter(ID %in% input$plot1_selected) %>%
        mutate(Date=as.character(Date))
    }
  })
  
  ### Second column
  
  ## Text: description
  output$text2 <- renderText({
    if (isTruthy(data2()) && nrow(data2())>0) {
      "Histogram of positive residue (micrograms per part). Hover over a bar to provide more information."
    } else if (isTruthy(data2())) {
      "Note: no points in CSV to plot."
    } else {
      "Note: no CSV file currently selected."
    }
  })
  
  ## Plot: histogram
  output$plot2 <- renderGirafe({
    if (isTruthy(data2()) && nrow(data2())>0) {
      # Histogram using Freedman-Diaconis Rule (unless bins are too wide)
      plot1 <- data2() %>%
        ggplot(aes(x=Value, y=after_stat(density))) + 
        geom_histogram_interactive(fill="#2F7F7B", boundary=0, binwidth=min(2*IQR(data2()$Value)*nrow(data2())^(-1/3), max(data2()$Value)/5), 
                                   aes(tooltip=paste0("Range: ", round(after_stat(xmin), 2), " - ", round(after_stat(xmax), 2), "\n Density: ", 
                                                      round(after_stat(density), 4)), 
                                       data_id=after_stat(density))) +
        labs(x="Residue (micrograms per part)", y="Density") +
        theme_bw() +
        theme(plot.background=element_rect(fill="#D03E6C"), 
              text=element_text(color="white", family="Nunito", size=10*input$scale),
              axis.text=element_text(color="white"))
      
      girafe(plot1, width_svg=8, height_svg=4, 
             desc="Histogram of positive residue (micrograms per part)",
             options=list(opts_tooltip(css=paste0("background:black;color:white;padding:6px 8px;border-radius:4px;font-size:", 15*input$scale, "px;")),
                          opts_hover(css="fill:#F2B705;"),
                          opts_selection(type="none"),
                          opts_toolbar(hidden=c("fullscreen", "zoom_onoff"))))
      
    }
  })
  
  ## Text: number of 0s
  output$text3 <- renderText({
    if (isTruthy(data1())) {
      zeros <- data1() %>% filter(Value==0) %>% nrow()
      if (zeros==1) {
        "Note: 1 entry with a value of 0 not displayed."
      } else if (zeros>1) {
        paste0("Note: ", zeros, " entries with values of 0 not displayed.")
      }
    }
  })
  
  ## Text: Anderson-Darling test
  output$text4 <- renderText({
    if (isTruthy(data2()) && nrow(data2())>7) {
      ad_p <- ad_pvalue(data1()$Value)
      if (ad_p>=0.001) {
        paste0("p-value: ", round(ad_p, 3))
      } else if (ad_p<0.001) {
        paste0("p-value: <0.001")
      }
    } else if (isTruthy(data2())) {
      "Note: AD test requires at least 7 observations."
    } else {
      "Note: no data to use." 
    }
  })
  
}

shinyApp(ui = ui, server = server)
  
  
  
  











