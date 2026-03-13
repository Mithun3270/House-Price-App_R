library(shiny)
library(ggplot2)
library(dplyr)
library(corrplot)
library(DT)
library(shinyjs)
library(scales)

# Load and preprocess dataset
df <- read.csv("C:/Users/mmith/OneDrive/Desktop/house_price_app.R/data/Housing.csv", stringsAsFactors = FALSE)
df$mainroad <- ifelse(tolower(df$mainroad) == "yes", 1, 0)
df$guestroom <- ifelse(tolower(df$guestroom) == "yes", 1, 0)
df$basement <- ifelse(tolower(df$basement) == "yes", 1, 0)
df$hotwaterheating <- ifelse(tolower(df$hotwaterheating) == "yes", 1, 0)
df$airconditioning <- ifelse(tolower(df$airconditioning) == "yes", 1, 0)
df$prefarea <- ifelse(tolower(df$prefarea) == "yes", 1, 0)
df$furnishingstatus_num <- ifelse(tolower(df$furnishingstatus) == "furnished", 2,
                                  ifelse(tolower(df$furnishingstatus) == "semi-furnished", 1, 0))

# Price limits
min_price <- min(df$price, na.rm = TRUE)
max_price <- max(df$price, na.rm = TRUE)

# Simple linear models for prediction
area_model <- lm(area ~ price, data = df)
bedroom_model <- lm(bedrooms ~ price, data = df)
bathroom_model <- lm(bathrooms ~ price, data = df)
parking_threshold <- min(df$price[df$parking == 1], na.rm = TRUE)

# UI
ui <- fluidPage(
  useShinyjs(),
  tags$head(
    tags$style(HTML("
body{
background-color:#00ffff!important;
color:#000000;
}
.panel{
background-color:rgba(255,255,255,0.1);
padding:20px;
border-radius:10px;
box-shadow:0 0 15px rgba(0,255,255,0.5);
color:#000000;
}
table,table td,table th{
color:#000!important;
background:#fff!important;
font-weight:500!important;
}
table.dataTable tbody td{
color:#000!important;
background-color:#ffffff!important;
}
table.dataTable thead th{
background-color:#1769aa!important;
color:#fff!important;
font-size:15px!important;
font-weight:bold!important;
}
table.dataTable tbody tr:hover{
background-color:#e8f4ff!important;
}
#prediction_output{
animation:fadeIn 0.7s ease-in-out;
}
#prediction_output table{
border-radius:10px!important;
border:2px solid rgba(255,255,255,0.3)!important;
box-shadow:0 0 20px rgba(255,255,255,0.25)!important;
}
#prediction_output th{
font-size:16px!important;
font-weight:bold!important;
}
#prediction_output td{
font-size:15px!important;
}
@keyframes fadeIn{
from{opacity:0;transform:translateY(10px);}
to{opacity:1;transform:translateY(0px);}
}
.eda-card{
background:rgba(255,255,255,0.15);
padding:15px;
border-radius:15px;
box-shadow:0 0 10px rgba(255,255,255,0.2);
transition:0.3s;
}
.eda-card:hover{
transform:scale(1.02);
box-shadow:0 0 20px rgba(255,255,255,0.35);
}
.navbar,.nav-tabs>li>a{
color:#ffffff!important;
font-weight:bold!important;
}
.nav-tabs>li.active>a{
background:#1b3358!important;
color:#fff!important;
border-bottom:3px solid #4bc0ff!important;
}
.nav-tabs>li>a:hover{
background:#26446e!important;
}
.heatmap-container {
  display: flex;
  justify-content: center;
  align-items: center;
  overflow: auto;
}
"))
  ),
  
  navbarPage("🏡House Price Prediction & Analysis",
             
             # Price Input & Prediction
             tabPanel("Price Input & Prediction",
                      fluidRow(
                        column(4,
                               div(class="panel",
                                   h2("✨Enter Price"),
                                   numericInput("price","Enter House Price (₹):", value=NA, min=0, max=max_price, step=1000),
                                   tags$div(style="margin-top:12px;",
                                            HTML(paste0("<b>Minimum House Price:</b>₹",format(min_price,big.mark=","),"<br>","<b>Maximum House Price:</b>₹",format(max_price,big.mark=","),"<br><br>"))
                                   ),
                                   htmlOutput("warn"),
                                   actionButton("predict","Predict Features",class="btn btn-primary"),
                                   br(),br(),
                                   actionButton("reset","Reset",class="btn btn-secondary")
                               )
                        ),
                        column(8,
                               div(class="panel",
                                   h2("📊Predicted House Features"),
                                   tableOutput("prediction_output")
                               )
                        )
                      )
             ),
             
             # Dataset Table
             tabPanel("Dataset Table",
                      div(class="panel",
                          h2("📘Full Dataset"),
                          DTOutput("data_table")
                      )
             ),
             
             # EDA Plots
             tabPanel("EDA Plots",
                      fluidRow(
                        column(6,
                               div(class="panel mini-plot",
                                   h2("📈Price vs Area"),
                                   plotOutput("plot_area",height="240px",click="plot_area_click")
                               )
                        ),
                        column(6,
                               div(class="panel mini-plot",
                                   h2("🛏Bedrooms vs Price"),
                                   plotOutput("plot_bed",height="240px",click="plot_bed_click")
                               )
                        )
                      ),
                      fluidRow(
                        column(6,
                               div(class="panel mini-plot",
                                   h2("Histogram: Price Distribution"),
                                   plotOutput("plot_price_hist",height="240px",click="plot_price_hist_click")
                               )
                        ),
                        column(6,
                               div(class="panel mini-plot",
                                   h2("Histogram: Area Distribution"),
                                   plotOutput("plot_area_hist",height="240px",click="plot_area_hist_click")
                               )
                        )
                      ),
                      fluidRow(
                        column(6,
                               div(class="panel mini-plot",
                                   h2("Scatter: Price vs Bathrooms"),
                                   plotOutput("plot_price_bath",height="240px",click="plot_price_bath_click")
                               )
                        ),
                        column(6,
                               div(class="panel mini-plot",
                                   h2("Boxplot: Furnishing Status vs Price"),
                                   plotOutput("plot_furnish_box",height="240px",click="plot_furnish_box_click")
                               )
                        )
                      )
             ),
             
             # Correlation Heatmap
             tabPanel("Correlation Heatmap",
                      div(class="panel",
                          h2("🔥Correlation Heatmap"),
                          div(class="heatmap-container",
                              plotOutput("heatmap", height = "700px", width = "700px", click = "heatmap_click")
                          )
                      )
             )
  )
)

# Server
server <- function(input, output, session){
  
  # Reset input
  observeEvent(input$reset,{
    updateNumericInput(session,"price",value=NA)
    output$prediction_output <- renderTable({NULL})
    output$warn <- renderUI({""})
  })
  
  # Warning for low price
  observeEvent(input$price,{
    if(!is.na(input$price) && input$price < min_price){
      output$warn <- renderUI({
        HTML(paste0("<div class='warning-text'>⚠Please enter a price above ₹",format(min_price,big.mark=",")," — model may be unreliable for values outside dataset range.</div>"))
      })
    } else {
      output$warn <- renderUI({""})
    }
  })
  
  # Predict features
  observeEvent(input$predict,{
    req(input$price)
    if(!is.na(input$price) && input$price < min_price) return(NULL)
    
    price <- input$price
    est_area <- round(predict(area_model,data.frame(price=price)))
    est_bedrooms <- max(1,round(predict(bedroom_model,data.frame(price=price))))
    est_bathrooms <- max(1,round(predict(bathroom_model,data.frame(price=price))))
    est_parking <- ifelse(price >= parking_threshold,1,0)
    
    output$prediction_output <- renderTable({
      data.frame(
        Feature = c("Estimated Area (sq ft)","Estimated Bedrooms","Estimated Bathrooms","Estimated Parking Spaces"),
        Value = c(est_area,est_bedrooms,est_bathrooms,est_parking),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }, striped=TRUE, bordered=TRUE, spacing="xs")
  })
  
  # Dataset table
  output$data_table <- renderDT({
    datatable(
      df %>% select(price,area,bedrooms,bathrooms,stories,parking,mainroad,guestroom,basement,airconditioning,prefarea,furnishingstatus),
      options = list(
        pageLength = 10,
        lengthMenu = c(5,10,20,50),
        scrollX = TRUE,
        dom = 'Blfrtip',
        buttons = c('copy','csv','excel'),
        columnDefs = list(list(className='dt-center',targets="_all"))
      ),
      rownames = FALSE,
      class = "cell-border stripe"
    ) %>% formatCurrency('price', currency="₹", digits=0)
  }, server = FALSE)
  
  # EDA Plots
  output$plot_area <- renderPlot({
    ggplot(df,aes(x=area,y=price))+
      geom_point(alpha=0.75,color="#00c6ff",size=2)+
      geom_smooth(method="lm",color="#ffd166",linewidth=1.2)+
      scale_y_continuous(labels=comma)+scale_x_continuous(labels=comma)+
      labs(x="Area (sq ft)",y="Price (₹)")+
      theme_minimal(base_size=12)
  })
  
  output$plot_bed <- renderPlot({
    ggplot(df,aes(x=factor(bedrooms),y=price))+
      geom_boxplot(fill="#ff6f61",color="#2b2b2b",alpha=0.85)+
      scale_y_continuous(labels=comma)+labs(x="Bedrooms",y="Price (₹)")+
      theme_minimal(base_size=12)
  })
  
  output$plot_price_hist <- renderPlot({
    ggplot(df,aes(x=price))+
      geom_histogram(binwidth=500000,fill="#6a5acd",color="white",alpha=0.95)+
      scale_x_continuous(labels=comma)+labs(x="Price (₹)",y="Count")+
      theme_minimal(base_size=12)
  })
  
  output$plot_area_hist <- renderPlot({
    ggplot(df,aes(x=area))+
      geom_histogram(binwidth=500,fill="#20c997",color="white",alpha=0.95)+
      scale_x_continuous(labels=comma)+labs(x="Area (sq ft)",y="Count")+
      theme_minimal(base_size=12)
  })
  
  output$plot_price_bath <- renderPlot({
    ggplot(df,aes(x=factor(bathrooms),y=price))+
      geom_jitter(width=0.2,alpha=0.6,color="#ff8c00")+
      stat_summary(fun=median,geom="point",size=3,color="#2b7a78")+
      scale_y_continuous(labels=comma)+labs(x="Bathrooms",y="Price (₹)")+
      theme_minimal(base_size=12)
  })
  
  output$plot_furnish_box <- renderPlot({
    ggplot(df,aes(x=furnishingstatus,y=price,fill=furnishingstatus))+
      geom_boxplot()+
      scale_fill_manual(values=c("#ffd700","#ff69b4","#9370db"))+
      scale_y_continuous(labels=comma)+labs(x="Furnishing Status",y="Price (₹)")+
      theme_minimal(base_size=12)+theme(legend.position="none")
  })
  
  # UPDATED: Correlation Heatmap - Fixed to show decimal values clearly
  output$heatmap <- renderPlot({
    # Select numeric columns
    numeric_df <- df %>% select_if(is.numeric)
    
    # Calculate correlation matrix
    C <- cor(numeric_df, use = "pairwise.complete.obs")
    
    # Set up color palette
    col1 <- colorRampPalette(c("#8B0000", "#FF0000", "#FFD700", "#00FF7F", "#1E90FF", "#00008B"))
    
    # Create the correlation plot with better formatting
    corrplot(C, 
             method = "color",        # Use colored squares
             col = col1(200),         # Color gradient
             type = "upper",          # Show upper triangle only
             order = "original",      # Keep original order
             addCoef.col = "white",   # White coefficient text
             number.cex = 0.8,        # Coefficient text size
             tl.col = "white",        # Text label color
             tl.srt = 45,             # Text label rotation
             diag = TRUE,             # Show diagonal
             # Better formatting for coefficients
             number.digits = 2,       # Show 2 decimal places
             number.font = 2,         # Bold font for coefficients
             cl.cex = 0.8,            # Color legend text size
             mar = c(0, 0, 0, 0))     # Margins
    
    # Add title
    title(main = "Correlation Matrix", line = -1, col.main = "white", cex.main = 1.5)
    
  }, height = 700, width = 700)
  
  # Modal to show enlarged plots
  show_big_plot_modal <- function(plotOutputId, title="Plot"){
    showModal(modalDialog(
      title = title,
      size = "l",
      easyClose = TRUE,
      footer = modalButton("Close"),
      tagList(
        div(style="width:100%;",plotOutput(plotOutputId,height="650px"))
      )
    ))
  }
  
  # Enlarged plot observers
  observeEvent(input$plot_area_click,{show_big_plot_modal("plot_area_big","Price vs Area—Enlarged")})
  observeEvent(input$plot_bed_click,{show_big_plot_modal("plot_bed_big","Bedrooms vs Price—Enlarged")})
  observeEvent(input$plot_price_hist_click,{show_big_plot_modal("plot_price_hist_big","Price Distribution—Enlarged")})
  observeEvent(input$plot_area_hist_click,{show_big_plot_modal("plot_area_hist_big","Area Distribution—Enlarged")})
  observeEvent(input$plot_price_bath_click,{show_big_plot_modal("plot_price_bath_big","Price vs Bathrooms—Enlarged")})
  observeEvent(input$plot_furnish_box_click,{show_big_plot_modal("plot_furnish_box_big","Furnishing Status vs Price—Enlarged")})
  observeEvent(input$heatmap_click,{show_big_plot_modal("heatmap_big","Correlation Heatmap—Enlarged")})
  
  # Enlarged plots
  output$plot_area_big <- renderPlot({
    ggplot(df,aes(x=area,y=price))+
      geom_point(alpha=0.9,color="#00c6ff",size=2.5)+
      geom_smooth(method="lm",color="#ffd166",linewidth=1.4)+
      scale_y_continuous(labels=comma)+scale_x_continuous(labels=comma)+
      labs(x="Area (sq ft)",y="Price (₹)",title="Price vs Area")+
      theme_minimal(base_size=16)
  })
  
  output$plot_bed_big <- renderPlot({
    ggplot(df,aes(x=factor(bedrooms),y=price))+
      geom_boxplot(fill="#ff6f61",color="#2b2b2b",alpha=0.95)+
      scale_y_continuous(labels=comma)+
      labs(x="Bedrooms",y="Price (₹)",title="Price Distribution by Bedrooms")+
      theme_minimal(base_size=16)
  })
  
  output$plot_price_hist_big <- renderPlot({
    ggplot(df,aes(x=price))+
      geom_histogram(binwidth=500000,fill="#6a5acd",color="white",alpha=0.95)+
      scale_x_continuous(labels=comma)+labs(x="Price (₹)",y="Count",title="Price Distribution")+
      theme_minimal(base_size=16)
  })
  
  output$plot_area_hist_big <- renderPlot({
    ggplot(df,aes(x=area))+
      geom_histogram(binwidth=500,fill="#20c997",color="white",alpha=0.95)+
      scale_x_continuous(labels=comma)+labs(x="Area (sq ft)",y="Count",title="Area Distribution")+
      theme_minimal(base_size=16)
  })
  
  output$plot_price_bath_big <- renderPlot({
    ggplot(df,aes(x=factor(bathrooms),y=price))+
      geom_jitter(width=0.2,alpha=0.7,color="#ff8c00")+
      stat_summary(fun=median,geom="point",size=4,color="#2b7a78")+
      scale_y_continuous(labels=comma)+labs(x="Bathrooms",y="Price (₹)",title="Price vs Bathrooms")+
      theme_minimal(base_size=16)
  })
  
  output$plot_furnish_box_big <- renderPlot({
    ggplot(df,aes(x=furnishingstatus,y=price,fill=furnishingstatus))+
      geom_boxplot()+
      scale_fill_manual(values=c("#ffd700","#ff69b4","#9370db"))+
      scale_y_continuous(labels=comma)+labs(x="Furnishing Status",y="Price (₹)",title="Furnishing Status vs Price")+
      theme_minimal(base_size=16)+theme(legend.position="none")
  })
  
  # UPDATED: Enlarged heatmap with better formatting
  output$heatmap_big <- renderPlot({
    # Select numeric columns
    numeric_df <- df %>% select_if(is.numeric)
    
    # Calculate correlation matrix
    C <- cor(numeric_df, use = "pairwise.complete.obs")
    
    # Set up color palette
    col1 <- colorRampPalette(c("#8B0000", "#FF0000", "#FFD700", "#00FF7F", "#1E90FF", "#00008B"))
    
    # Create the correlation plot with better formatting
    corrplot(C, 
             method = "color",        # Use colored squares
             col = col1(200),         # Color gradient
             type = "upper",          # Show upper triangle only
             order = "original",      # Keep original order
             addCoef.col = "white",   # White coefficient text
             number.cex = 1.2,        # Larger coefficient text size for big view
             tl.col = "white",        # Text label color
             tl.srt = 45,             # Text label rotation
             tl.cex = 1.2,            # Larger text labels
             diag = TRUE,             # Show diagonal
             number.digits = 2,       # Show 2 decimal places
             number.font = 2,         # Bold font for coefficients
             cl.cex = 1.0,            # Color legend text size
             mar = c(0, 0, 2, 0))     # Margins with space for title
    
    # Add title
    title(main = "Correlation Matrix - Detailed View", line = 0.5, col.main = "white", cex.main = 1.8)
    
  }, height = 900, width = 900)
}

# Run app
shinyApp(ui = ui, server = server)