##ThinTins App Code###

#Packages
library(shiny)
library(DT)
library(ggplot2)
library(dplyr)
library(nortest)
library(ggiraph)
library(shinyjs)
library(shinycssloaders)
library(later)

#Importing functions
source("functions.R")

#Setting up UI 
ui <- fluidPage(
  useShinyjs(),
  tags$title("Residue Explorer - ThinTin Toy Traders"), 
  includeCSS("www/styles.css"),
  
  div(
    class = "page-header",
    
    h1(
      "Residue Explorer",
      class = "page-title"
    )
  ),
    
 
  tabsetPanel(
    tabPanel(title = "Data Input and Analysis",
             sidebarLayout(
               sidebarPanel(
                 class = "side_bar_style",
                 
                 tags$h2("Data and Specification Input", style= "font-weight:bold;"),
                 tags$br(),
                 tags$h3("Dataset Specifications:", style= "font-weight:bold;"),
                 
                 fileInput("rawdata", "Upload your .csv data file here:", accept =".csv",
                 buttonLabel = "Browse...",
                 placeholder = "No file selected"
               ),
               
               #Adding alternative key-board accessible button to upload file
               
               tags$button(
                 type = "button",
                 id = "keyboard_upload",
                 "Choose file using keyboard"
               ),
                           
               
               
               tags$script(HTML("
                                document.getElementById('keyboard_upload')
                                  .addEventListener('click', function() {
                                    document.getElementById('rawdata').click();
                                  });
                              ")),
                
               selectInput("product", "Select product:",
                             choices = NULL, selected = ""),
               tags$br(),
               
               dateRangeInput("date_range", "Select the date range:",
                              start = NULL, max = NULL,
                              format = "dd/mm/yyyy"),
               tags$br(),
               
               tags$h3("Flagging Specifications", style= "font-weight:bold;"),
               
               tags$br(),
               
               tags$h4("Specifications for Flag 1 (Multiple Sample Threshold)", style= "font-weight:bold; text-align: center;"),
               tags$br(),
               numericInput("n_flag1",
                               "Sample number",
                               value = 1,
                              min = 1),
               numericInput("spec_flag1",
                            "Specification (\u2265)",
                            value = 1,
                            min = 0),
               tags$h4("Specifications for Flag 2 (Single Sample Threshold)", style= "font-weight:bold; text-align: center;"),
               tags$br(),
               numericInput("spec_flag2",
                            "Specification (\u2265)",
                            value = 1,
                            min = 0),
            
               actionButton("goButton", "Run Analysis", class = "btn-success"),
              
              width = 3  
               
               ),
               
               mainPanel(
                 
                 #Conditional panel for initial display message, disappears when goButton is clicked
                 conditionalPanel(
                   condition = "input.goButton == 0",
                   div(
                     class = "wellcome_box",
                   
                   h2("Wellcome to the residue explorer dashboard.", class="wellcome_text"),
                   h3("Please specify your inputs to start and click Run Analysis", class="wellcome_text")
                 )),
                 
                 #UI to be rendered when goButton is clicked
                 uiOutput("results")%>%
                   withSpinner(
                     type = 1,
                     color = "#2F7F7B",
                   ),
                 
                 width = 9
             ),
               
    )),
    
    tabPanel("Data",
             
             #Conditional panel to display temporary text
             
             conditionalPanel(
               condition = "input.goButton == 0",
               
               div(
                class = "temporary_text",
                tags$h2("Full Data Table"),
                tags$h3("Please specify your inputs in the 'Data inputs and Analysis' tab"),
                tags$h3("to complete analysis and create data table.")
             )),
             
             #UI to be rendered when goButton is clicked
                             
             uiOutput("data_tab"), 
    )
  )
  
)

#Setting up server

server <- function(input, output, session) {

##FILE AND INPUTS VALIDITY CHECKS AND CONTROLS##
  
#Checking file input prior to analysis is valid

#Creating reactive value to control analysis start
check_file <- reactiveVal()

#Check file is the correct type  
observeEvent(input$rawdata, {
  req(input$rawdata)
  
  if (!grepl("\\.csv$", input$rawdata$name, ignore.case = TRUE)) {
    
    check_file(FALSE)
    
    #Error pop up
    showModal(modalDialog(
      title = "Invalid File Format",
      "Please upload a CSV (.csv) file.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
    
  }else
    #If pass, check file passes
    check_file(TRUE)
})  

#Check format of the data is correct:
observeEvent(input$rawdata, {
  req(check_file() == TRUE)
  
  df <-read.csv(input$rawdata$datapath)
  
  #Check that file is populated with more than 1 column
  if (ncol(df) <2){
    check_file(FALSE)
    
    showModal(modalDialog(
      title = "Invalid Data Input Format",
      "Data is missing columns for values.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
    return()
    
  }       
  
  #Check that file is not completely empty except for date
  if (all(is.na(as.matrix(df[-1])))){
    check_file(FALSE)
    
    showModal(modalDialog(
      title = "Invalid Data Input Format",
      "Product columns contain no data.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
    return()
  }
  
  #Getting the count of non-numeric values except for NAs
  non_numeric_count <- sum(sapply(df[-1], function(x) {
    sum(!is.na(x) & is.na(suppressWarnings(as.numeric(as.character(x)))))
  }))
  
  #Checking that all values aside from dates are numeric (except for NAs)
  if(non_numeric_count> 0){
    
    check_file(FALSE)
    
    showModal(modalDialog(
      title = "Invalid Data Input Format",
      "Residue data required format must be numeric or empty. Invalid data inputs are present.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
    
    return()
  }
  
  #Converting column 1 into date format
  df[[1]] <- as.Date(df[[1]], format = ("%Y-%m-%d"))
  
  #Checking if dates are present and in date format (if not date conversion yields NA)
  if (sum(is.na(df[[1]])) > 0){
    
    check_file(FALSE)
    
    showModal(modalDialog(
      title = "Invalid Data Input Format",
      "Date must be in column 1. Either Date is not in column 1, or there are missing date values.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
    return()
  }
  
  #If all pass, check file passes
  else
    check_file(TRUE)
  
})



#Changing input options based on file uploaded

#Reactive element based on file being uploaded, reads file and changes date format
input_data <- reactive({
    req(check_file() == TRUE)
    req(input$rawdata)
    
    df <-read.csv(input$rawdata$datapath)
    df[[1]] <- as.Date(df[[1]], format= "%Y-%m-%d")
    df
    
  })

#Product select options update based on values in uploaded file
  observeEvent(input_data(), {
    req(check_file() == TRUE)
    prod_names <- names(input_data())[-1]
    updateSelectInput(
      session,
      "product",
      choices = prod_names,
      selected = prod_names[1]
    )
  })
  
#Date range options update based on values in uploaded file
    observeEvent(input_data(), {
    req(check_file() == TRUE)
    updateDateRangeInput(
      session,
      "date_range",
      start = min(input_data()[,1]),
      end = max(input_data()[,1]),
      min = min(input_data()[,1]),
      max = max(input_data()[,1])
    )
  })
    
  
#Ensuring numeric inputs can't be left empty
  observe({
    if (is.na(input$n_flag1)){
      updateNumericInput(session, "n_flag1", value = 1)
    }
  })
  
  observe({
    if (is.na(input$spec_flag1)){
      updateNumericInput(session, "spec_flag1", value = 1)
    }
  })
  
  observe({
    if (is.na(input$spec_flag2)){
      updateNumericInput(session, "spec_flag2", value = 1)
    }
  })
  
#Checking user select and numeric inputs are valid

#New reactive value to control analysis start    
check_input <- reactiveVal()

#Check that end date is not earlier than start date
observeEvent(input$date_range, {
  req(input$date_range)
  
  if(input$date_range[2] < input$date_range[1]) {
    check_input(FALSE)
    
    showModal(modalDialog(
      title = "Invalid Input",
      "The end date cannot be before the start date.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  }
})

#Check that the n_flag1 is not greater than the number of total samples in the data
observeEvent(input$n_flag1, {
  req(input$n_flag1)
  req(input_data())
  
  df <- input_data()
  max_n <- nrow(input_data())
  
  if(input$n_flag1 > max_n){
    
    check_input(FALSE)
    
    showModal(modalDialog(
      title = "Invalid Input",
      "Flag 1 sample number exceeds the number of entries in the data.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
  }
  
})


observeEvent(input$goButton, {
  req(check_input() == TRUE)
  req(input$date_range)
  req(input$n_flag1)
  req(input$spec_flag1)
  req(input$spec_flag2)

 #Creating vector of numeric inputs 
val_vector <- c(input$n_flag1, input$spec_flag1, input$spec_flag2)


#Checking if negative values are manually inputted
if (any(val_vector<0) == TRUE){
   check_input(FALSE)
   
   showModal(modalDialog(
     title = "Invalid Input",
     "Flag speifications must be \u22650. One or more flag specifications are negative.",
     easyClose = TRUE,
     footer = modalButton("Close")
   ))
   
}

#Checking that numeric inputs are numeric
else if (is.numeric(val_vector) == FALSE){
  check_input(FALSE)
  
  showModal(modalDialog(
    title = "Invalid Input",
    "Flag speifications must be numeric. At least one of the specifications is not numeric.",
    easyClose = TRUE,
    footer = modalButton("Close")
  ))
}

#Checking that flag 1 spec is not 0
else if (val_vector[2] == 0){
  showModal(modalDialog(
    title = "Warning",
    "Flag 1 Threshold is set to 0. Please confirm input before continuing. ",
    easyClose = TRUE,
    footer = modalButton("Close")
  ))
}

#Checking that flag 2 spec is not 0
else if (val_vector[3] == 0){
  showModal(modalDialog(
    title = "Warning",
    "Flag 2 Threshold is set to 0. Please confirm input before continuing. ",
    easyClose = TRUE,
    footer = modalButton("Close")
  ))
}

#If all pass, check input passes
  else
    check_input(TRUE)
})

#Checking inputs and files are present when goButton clicked
observeEvent(input$goButton, {
  if (is.null(input$rawdata) == TRUE){
    check_input(FALSE)
    
    showModal(modalDialog(
      title = "Missing Input",
      "No data file was uploaded.",
      easyClose = TRUE,
      footer = modalButton("Close")
    ))
    
    return()
  }
  
  else 
    check_input(TRUE)
})
  
##ANALYSIS##

#Setting reactive values to be filled downstream
  qc_table_data <- reactiveVal()
  master_data <- reactiveVal()
  p_value <- reactiveVal()
  zero_count <- reactiveVal()
  total_count <- reactiveVal()
  table_display <- reactiveVal()
  final_table <- reactiveVal()
  qc_master <- reactiveVal()
  plot_reset <- reactiveVal(0)
  load_results <- reactiveVal(0)
  
#Create filtered data based on initial user inputs  
  filtered_data <- eventReactive(input$goButton, {
    req(check_input() == TRUE)
    req(input_data())
    req(input$product)
    req(input$date_range)
    req(input$n_flag1)
    req(input$spec_flag1)
    req(input$spec_flag2)
    
    #Renaming column 1 to Date
    df <- input_data()
    names(df)[1] <- "Date"
    
    #Filtering based on chosen date input and product
    df <- df[
      df$Date >= input$date_range[1] &
        df$Date <= input$date_range[2],
      c(1, which(names(df) == input$product))
    ]
    
    #Removing rows with no values
    df <- na.omit(df)
    
    #Creating Flag column
    df <- df %>% mutate(Flag = NA)
    
    #Populating Flag column with flag_points function
    df["Flag"] <- flag_points(df[[2]],input$spec_flag1, input$n_flag1, input$spec_flag2)

    #Creating Flag_Type column
    df["Flag_Type"] <- NA
    
    #Populating Flag_Type column based on flagged samples and specs
    for(i in 1:nrow(df)) {
      if (df[i, 3] == "TRUE") {
        df[i, 4]<- ifelse(df[i, 2] >= input$spec_flag2, "Flag 2",
                          ifelse(df[i, 2] >= input$spec_flag1, "Flag 1", "No Flag"))}
      else{
        df[i, 4] <- "No Flag"
      }
    }
    
    #Creating RowID column
    df$RowID <- seq_len(nrow(df))
    
    #Finally, return the df
    df
  }) 
  
#Adding 1 to load_results() reactive value for rendering of analysis downstream  
  observeEvent(input$goButton, {
    req(check_input() == TRUE)
    load_results(load_results() + 1)
  })

#Populating our master data with the filtered data 
#Master data is our display table to which further row exclusions and filtering is applied
#filtered data is our master file with no further changes used to revert any further exclusions and filtering
  observeEvent(input$goButton,{
    req(check_input() == TRUE)
    df <- filtered_data()
    master_data(df)
  })
 
#Rendering filtered data on data tab with master_data   
  output$data_table <- renderDT({
    df <- master_data() 
    
    #Changing date to character so correct format is displayed
    df <- df %>% dplyr::mutate(Date = as.character(Date))
    
    #Changing product column name for better description
    colnames(df)[2] <- "Residue (\U00B5g per Part)"
    datatable(df,selection= "multiple", filter="top")
  })

#Creating qc_table based on flagged points    
  
  observeEvent(input$goButton, {
    req(check_input() == TRUE)
    qc_table_data(
      
      #Filtering based on Flag and removing Flag column (displaying only Flag_Type)
      filtered_data()%>% dplyr::filter( .data[["Flag"]] == "TRUE")%>% select(-3) %>%
        
        #Changing date to character so correct format is displayed
        dplyr::mutate(Date = as.character(Date))
    )
    
    #populating qc_master and final_table as qc_table_data for downstream analyses
    #final_table is the display table
    #qc_master is our table used to apply any row exclusions or filtering
    #qc_table_data is our original table with ALL flagged points used to revert any further exclusions or filtering
    qc_master(qc_table_data())
    final_table(qc_table_data())
    
  })

#When our master data is created, calculate the p value with ad_pvalue function 
#And rounded to 5 significant figures
  observeEvent(master_data(),{
    test <- ad_pvalue(master_data()[[2]])
    test <- signif(test, digits = 5)
    p_value(test)
  })

#Reactive values for zero_count and total count    
  observeEvent(input$goButton,{
    req(check_input() == TRUE)
    
    #Count number of 0s in the filtered data
    count= sum(master_data()[[2]]==0, na.rm = TRUE)
    zero_count(count)
    
    #Count total samples in the filtered data
    total=nrow(master_data())
    total_count(total)
  })
  
#Rendering initial analysis page
  output$results <- renderUI({

#Require goButton to be clicked at least once 
    req(load_results() > 0) 
    req(check_input() == TRUE)

#Results UI
    tagList(
      tags$h2("Results", style= "font-weight:bold; color: #2F7F7B; font-family: 'Nunito', 'Arial', sans-serif;"),
      tags$br(),
      div(
        class = "results_page_layout",
       
         div(
          class = "density_plot_style",
          
          #Adding alternative text to plot
          tags$p(
            id = "density_description",
            class = "sr-only",
            "Density plot showing the distribution of residue."
          ),
          
          #Adding keyboard accessible download button
          downloadButton(
            "download_density",
            "Download density (PNG)"
          ),
          
          div(
          `aria-describedby` = "density_description",
          girafeOutput("density_plot", width = "100%"),
          ),
        ),
        
        div(
          class = "calc_summary_box",
        
          textOutput("zeros", inline = FALSE),
        textOutput("p_value", inline = FALSE)
        ),
      
        br(),
        div(
          class = "scatterplot_style",
          
          tags$p(
            #Adding alternative text to plot
            id = "scatterplot_description",
            class = "sr-only",
            "Scatterlot plot showing residue values over time, coloured by flag."
          ),
          
          #Adding keyboard accessible download button
          downloadButton(
              "download_scatter",
              "Download scatterplot (PNG)"
            ),
        
        div(
        `aria-describedby` = "scatterplot_description",
        girafeOutput("scatterplot", width = "100%"),
        )
   
      ),  
      ),
         
      
      actionButton("flag_button", "Display Flagged Points"),
      actionButton("hide_button", "Hide Table"),
      
      #Flag output UI to be rendered upon user interaction
      uiOutput("flag_output")
    )
  })

#UI for data table in data table tab
  output$data_tab <- renderUI({
    req(check_input() == TRUE)
    req(load_results()>0)
    tagList(
      div(
      class = "full_table",
      tags$h2("Full Data Table"),
      DTOutput("data_table")
    ))
  })

#Rendering density plot
    output$density_plot <- renderGirafe({
    #re-render when plot_reset changes
    plot_reset()
    req(master_data())
    product_name <- names(master_data()[2])
    print(head(master_data()))
    df <- master_data() %>% dplyr::filter( .data[[product_name]] > 0 ) 
    print(head(df))
    dens_plot <- df %>% ggplot(aes(x= .data[[product_name]])) +
          geom_density_interactive(
            fill="#2F7F7B", color="#FFF8EE", alpha=0.8)+
          labs(x = paste("\nUg per Part for", product_name), y = paste("Density\n")) +
          ggtitle(paste("Density Plot for Ug per Part for Product", product_name))+
          scale_x_continuous(breaks = scales::pretty_breaks(n = 14))+
          theme(axis.text = element_text(size =12), 
                axis.title = element_text(size=14, face = "bold"), 
                plot.title = element_text(size=16, face = "bold", hjust = 0.5))+
      theme(text = element_text(colour = "#2F7F7B"), axis.text = element_text(colour = "#2F7F7B"))+
      theme(legend.background = element_rect(fill = "#FFF8EE", colour = NA))+
          theme(plot.background = element_rect(fill = "#FFF8EE", colour = NA),)
    girafe(ggobj = dens_plot, width_svg = 10, height_svg = 4)      
  })

#Rendering zero count text    
  output$zeros <- renderText({
    req(zero_count())
    req(total_count())
    paste("There are", zero_count(), "datapoints with 0 residue, out of a total of", total_count(), "observations.")
  })
 
#Rendering p value text   
  output$p_value <- renderText({
    req(p_value())
    paste("The Anderson–Darling Test P-Value is:", p_value())})
  
  
#Rendering scatterplot  
  scatterplot <- reactive({
    #re-render when plot_reset changes
    plot_reset()
    req(master_data())
    product_name <- names(master_data()[2])
    scat_plot <- ggplot(master_data(), aes(x= .data[["Date"]], y=.data[[product_name]])) +
      geom_point_interactive(aes(data_id = RowID, 
                                 colour = Flag_Type,
                                 shape = Flag_Type,
                                 tooltip = paste0("Date:",Date, " ", "Residue:", .data[[product_name]], "ug per Part")))+
      scale_colour_manual(values = c("Flag 1" = "red","Flag 2" = "red","No Flag" = "#228B22"))+
      scale_shape_manual(values = c( "Flag 1" = 17,"Flag 2" = 4, "No Flag" = 16))+
      ggtitle(paste("Ug per Part for Product", product_name, "Over Time"))+
      scale_x_date(date_breaks = "1 month", date_labels = "%Y-%m-%d")+
      labs(x = "\nDate", y = "Ug per Part\n")+
      theme(axis.text.y = element_text(size =12), 
            axis.text.x = element_text(size = 12, angle = 45, vjust = 0.5), 
            axis.title = element_text(size=14, face = "bold"), 
            plot.title = element_text(size=16, face = "bold", hjust = 0.5))+
      theme(text = element_text(colour = "#2F7F7B"), axis.text = element_text(colour = "#2F7F7B"))+
      theme(legend.background = element_rect(fill = "#FFF8EE", colour = NA))+
      theme(plot.background = element_rect(fill = "#FFF8EE", colour = NA),)
  })
  
  output$scatterplot <- renderGirafe({
    
    girafe(ggobj = scatterplot(), width_svg = 10, height_svg = 4, options = list(opts_selection(type = "multiple",  css = "stroke:black;stroke-width:3px;")))
  })
  
#Creating download handler for download button  
  output$download_scatter <- downloadHandler(
    filename = function() {
      "scatterplot.png"
    },
    content = function(file) {
      ggsave(
        filename = file,
        plot = scatterplot(),
        device = "png",
        width = 8,
        height = 5,
        dpi = 300
      )
    }
  )

#Creating download handler for download button   
  output$download_density <- downloadHandler(
    filename = function() {
      "density.png"
    },
    content = function(file) {
      ggsave(
        filename = file,
        plot = density_plot(),
        device = "png",
        width = 8,
        height = 5,
        dpi = 300
      )
    }
  )

#Populating flag table display reactive value, table not displayed directly when goButton clicked     
  observeEvent(input$goButton, {
    table_display(FALSE)
  })
  
  
#Flag table displayed when display table button clicked  
  observeEvent(input$flag_button, {
    table_display(TRUE)
  })
  
#Create selected points object based on scatterplot interaction  
  selected_points <- eventReactive(input$scatterplot_selected,{
    
    #Based on original qc_table_data
    data <- qc_table_data()
    
    #Selecting row ids from qc_table_data based on row ids from selected points
    #Using RowID named column as qc_table has its own row ids, to match from original table RowIDs
    selected_rows <- which(
      data$RowID %in% as.numeric(input$scatterplot_selected)) 
    
    #Returns RowIDs from selected rows
    selected_rows
  })

#If scatterplot points are selected, display the flag table
#Otherwise, do not display flag table  
  observeEvent(input$scatterplot_selected, {
    if (length(selected_points()) > 0) {
      table_display(TRUE)
    } else
      table_display(FALSE)
  })

#If hide button is selected, do not display flag table  
  observeEvent(input$hide_button, {
    table_display(FALSE)
  })

#When display flag table is created (final_table) update date filters 
#to match min and max date from flag data  
  observeEvent(final_table(),{ 
    req(qc_table_data())
    
    updateDateRangeInput(
      session,
      "date_filter",
      start = min(qc_table_data()$Date, na.rm = TRUE),
      end = max(qc_table_data()$Date, na.rm = TRUE),
      min = min(qc_table_data()$Date, na.rm = TRUE),
      max = max(qc_table_data()$Date, na.rm = TRUE)
    )})

#When reset filter button is clicked, revert all filters and table to original settings
#Whilst still accounting for row exclusions
  
  observeEvent(input$reset, {
    #require qc_master data, which accounts for excluded rows
    req(qc_master())
    
    updateSelectInput(
      session,
      "flag_filter", 
      choices = c("All", "Flag 1", "Flag 2"),
      selected = "All")
    
    updateSelectInput(
      session,
      "condition_filter",
      choices = c("None", "Greater Than", "Less Than"),
      selected = "None")
    
    updateNumericInput(
      session,
      "threshold_filter",
      value = 0,)
    
    #update date filters min and max based on qc_master
    dates_filter <- range(qc_master()$Date, na.rm = TRUE)
    
    updateDateRangeInput(
      session,
      "date_filter",
      start = min(dates_filter[1]),
      end = max(dates_filter[2]),
      min = min(dates_filter[1]),
      max = max(dates_filter[2]))
    
    #Creating initial inputs to feed to qc_filter function
    #qc_filter filters flag data based on user inputs
    reset_inputs <- list(
      flag_filter = "All",
      condition_filter = "None",
      threshold_filter = 0,
      date_filter = dates_filter
    )
    
    #Create df based on qc_master (with excluded rows if applicable) and set inputs
    df <- qc_filter(qc_master(), reset_inputs)
    
    #Change display table to this df
    final_table(df)
    
  })
 
 #Create warning for invalid filter inputs for flag table 
  output$warnings <- renderText({
    validate(
      
      #Check if threshold filter is empty
      if (is.null(input$threshold_filter)){
        "Please enter a valid threshold value."
      }
      
      #Check if threshold filter is empty
      else if (is.na(input$threshold_filter)){
        "Please enter a valid threshold value."
      }  
      
      #Check if threshold filter is negative
      else if (input$threshold_filter <0) {
        "Threshold cannot be a negative value"
      }
      
      #Check if user is setting threshold to less than 0
      else if (input$condition_filter == "Less Than" & input$threshold_filter == 0){
        "Values cannot be selected bellow a threshold of 0."
      }
      
      #Check that end date is not earlier than start date
      else if (input$date_filter[2] < input$date_filter[1]){
        "End date cannot be earlier than start date."
      }
      
      #Check that there are rows in the final table
      else if(nrow(final_table())<1){
        "There no flagged values within the selected parameters"
      } 
    )
    
  })
  

#Display filtered flag table when filters applied  
   observeEvent(input$apply, {
    #Require qc_master(accounting for excluded rows) 
    req(qc_master())
    
    #Use qc_filter function and current inputs to create filtered version of qc_master
    df <- qc_filter(qc_master(), input)
    
    #Change display table to this df
    final_table(df)
  })

#Rendering Flag table UI   
  output$flag_output <- renderUI({
    req(table_display())
      
      div(class ="flag_data_style",
         
      h3("Flagged Data Points", style = "margin-top: 30px; font-weight: bold"),
      
        div(
          class = "top_filters", 
          
          selectInput("flag_filter", "Flag Type", choices = c("All", "Flag 1", "Flag 2")),
          
          selectInput("condition_filter", "Condition", choices = c("None", "Greater Than", "Less Than")),
          
          numericInput("threshold_filter", "Threshold", value = 0),
          
          dateRangeInput("date_filter", "Date Range", 
                         start = min(qc_table_data()$Date, na.rm = TRUE),
                         end = max(qc_table_data()$Date, na.rm = TRUE),
                         min = min(qc_table_data()$Date, na.rm = TRUE),
                         max = max(qc_table_data()$Date, na.rm = TRUE),
                       format = "dd/mm/yyyy"),
        ),
      div(
        class = "warnings_style", 
        textOutput("warnings")
      ),
      
      div(
        class = "apply_reset_buttons",
        actionButton("apply", "Apply"),
        actionButton("reset", "Reset Filters"),
        h4("Click apply button to re-generate table with filters applied."),
         
      ), 
        
      div(
          class = "flag_table_style",
          DTOutput("flag_table"),
        ),
      
      div(
          
          class = "lower_buttons",
          actionButton("visible_button", "Select Visible"),
          actionButton("exclude_rows", "Exclude Selected Rows"),
          actionButton("clear_selection", "Undo all selections"),
          actionButton("Undo", "Undo Exclusion")
          
      )
    )
     
  })
  
#Rendering our flag table  
  output$flag_table <- renderDT({
    #Require table display value to be TRUE
    req(table_display())
    
    #Try to get selected points on the plot
    #Method avoids issues if not points selected
    selected <- tryCatch(
      selected_points(),
      error = function(e) integer(0)
    )
    
    #Get column names of current final table
    col_names <- names(final_table())
    
    #Change product column name for better description
    col_names[2] <- "Residue (\U00B5g per Part)"
    
    #Display final_table, with selected rows if any, and add caption
    datatable(final_table(), colnames = col_names, selection=list(mode = "multiple", selected = selected), caption = "Table for Flagged Datapoints")
  })
  
#Setting proxy to flag table 
  proxy <- dataTableProxy("flag_table")

#Allowing table rows to be selected if scatterplots points selected after displayed    
  observeEvent(input$scatterplot_selected,{
    
    DT::selectRows(
      proxy,
     selected_points())
  })

#Allowing table rows to be selected based on rows currently displayed  
  observeEvent(input$visible_button, {
    req(input$flag_table_rows_current)
    
    DT::selectRows(
      proxy,
      input$flag_table_rows_current
    )
  })
 
#Set exclude rows button response   
  observeEvent(input$exclude_rows, {
    
    #Determine rows currently selected
    selected <- input$flag_table_rows_selected
    
    #Require more than 0 rows selected
    req(length(selected) > 0)
    
    #Get RowID values for selected rows
    excluded_ids <- final_table()$RowID[selected]
    
    #Obtain while master data (filtered data used for analysis, including No flag points)
    current_master <- master_data()
    
    #Remove excluded rows from current master data
    current_master <- current_master[
      !(current_master$RowID %in% excluded_ids),
    ]
    
    #Change master table to this df
    master_data(current_master)
    
    #Exclude rows from qc_master (flag table data)
    qc_current <- qc_master()
    qc_current <- qc_current[!(qc_current$RowID %in% excluded_ids),
    ]
    
    #Update qc_master with excluded rows (for use in flag table filtering)
    qc_master(qc_current)
    
    #Update display table based on new qc_master and existing filters
    final_table(qc_filter(qc_master(),input))
  })
  
#Deselect all rows in flag table when clear_selection clicked
#Update reactive value plot_reset to +1  
  observeEvent(input$clear_selection, {
    DT::selectRows(proxy, NULL)
    plot_reset(plot_reset()+1)
  })

#Set undo button response  
  observeEvent(input$Undo, {
    #Set master data to original filtered_data()
    df <- filtered_data()
    master_data(df)
    
    #Set qc_master to original qc_table_data
    qc_master(qc_table_data())
    
    #Set flag table display to reverted qc_master and existing filters
    final_table(qc_filter(qc_master(), input))
    
  })
  
}
  

shinyApp(ui, server)

