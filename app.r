# Simple Shiny Chat Application
# Install and load required packages

# Check and install required packages
required_packages <- c("shiny", "DT", "jsonlite", "lubridate")

install_if_missing <- function(packages) {
  for (pkg in packages) {
    if (!require(pkg, character.only = TRUE)) {
      install.packages(pkg, dependencies = TRUE)
      library(pkg, character.only = TRUE)
    }
  }
}

install_if_missing(required_packages)

# Load libraries
library(shiny)
library(DT)
library(jsonlite)
library(lubridate)

# Global reactive values to store chat messages
chat_data <- reactiveValues(
  messages = data.frame(
    timestamp = character(),
    user = character(),
    message = character(),
    stringsAsFactors = FALSE
  )
)

# UI
ui <- fluidPage(
  titlePanel("Simple Chat Application"),
  
  fluidRow(
    column(8,
      # Chat display area
      div(
        id = "chat_area",
        style = "height: 400px; overflow-y: auto; border: 1px solid #ccc; padding: 10px; background-color: #f9f9f9;",
        uiOutput("chat_display")
      )
    ),
    
    column(4,
      # User info and controls
      wellPanel(
        textInput("username", "Username:", value = "Anonymous"),
        hr(),
        h4("Online Users"),
        verbatimTextOutput("user_count")
      )
    )
  ),
  
  fluidRow(
    column(12,
      # Message input area
      div(
        style = "margin-top: 20px;",
        fluidRow(
          column(10,
            textInput("message_input", 
                     label = NULL, 
                     placeholder = "Type your message here...",
                     width = "100%")
          ),
          column(2,
            actionButton("send_btn", 
                        "Send", 
                        class = "btn-primary",
                        style = "width: 100%;")
          )
        )
      )
    )
  ),
  
  # Auto-refresh timer
  tags$script(HTML("
    setInterval(function(){
      Shiny.onInputChange('refresh_trigger', Math.random());
    }, 1000);
  ")),
  
  # JavaScript to handle Enter key
  tags$script(HTML("
    $(document).on('keypress', '#message_input', function(e) {
      if(e.which == 13) {
        $('#send_btn').click();
      }
    });
  "))
)

# Server
server <- function(input, output, session) {
  
  # Send message when button is clicked
  observeEvent(input$send_btn, {
    if(nchar(trimws(input$message_input)) > 0) {
      # Add new message to chat data
      new_message <- data.frame(
        timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
        user = ifelse(nchar(trimws(input$username)) > 0, trimws(input$username), "Anonymous"),
        message = trimws(input$message_input),
        stringsAsFactors = FALSE
      )
      
      chat_data$messages <- rbind(chat_data$messages, new_message)
      
      # Clear input
      updateTextInput(session, "message_input", value = "")
      
      # Keep only last 50 messages to prevent memory issues
      if(nrow(chat_data$messages) > 50) {
        chat_data$messages <- tail(chat_data$messages, 50)
      }
    }
  })
  
  # Display chat messages
  output$chat_display <- renderUI({
    if(nrow(chat_data$messages) == 0) {
      return(p("No messages yet. Start the conversation!", style = "color: #888;"))
    }
    
    message_divs <- lapply(1:nrow(chat_data$messages), function(i) {
      msg <- chat_data$messages[i, ]
      div(
        style = "margin-bottom: 10px; padding: 8px; background-color: white; border-radius: 5px; border-left: 3px solid #007bff;",
        strong(paste0(msg$user, ":")), 
        span(style = "color: #666; font-size: 0.8em; float: right;", msg$timestamp),
        br(),
        span(msg$message)
      )
    })
    
    do.call(tagList, message_divs)
  })
  
  # Display user count (simplified)
  output$user_count <- renderText({
    paste("Users in chat: 1") # In a real app, you'd track actual users
  })
  
  # Auto-scroll chat to bottom
  observe({
    input$refresh_trigger
    session$sendCustomMessage("scrollToBottom", "")
  })
}

# Custom message handler for auto-scrolling
addResourcePath("www", "www")

# Run the app
shinyApp(ui = ui, server = server)
