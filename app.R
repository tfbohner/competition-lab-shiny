library(shiny)
library(dplyr)
library(ggplot2)
library(ggpmisc)


comp <- read.csv("comp.csv") 

# Define UI for app that draws a histogram ----
ui <- fluidPage(
  
  # App title ----
  titlePanel("BPSC 146 competition experiment figures"),
  
  tabsetPanel(
    tabPanel("Scatter", 
             # Sidebar layout with input and output definitions ----
             sidebarLayout(
               
               # Sidebar panel for inputs ----
               sidebarPanel(
                 
                 # Input: Selector for choosing dataset ----
                 textInput("title", "Plot title"),
                 selectInput(inputId = "species",
                             label = "Choose the target species:",
                             choices = c("All","Amsinckia", "Bromus", "Chia")),
                 selectInput(inputId = "x",
                             label = "Choose x variable:",
                             choices = names(comp)),
                 textInput("xlab", "x-axis label"),
                 
                 selectInput(inputId = "y",
                             label = "Choose y variable:",
                             choices = names(comp)),
                 textInput("ylab", "y-axis label"),
                 
                 
                 selectInput(inputId = "color",
                             label = "Choose a color grouping varialbe:",
                             choices = c("None", "Species", "competitor", "Treatment")),
                 
                 selectInput(inputId = "facet_col",
                             label = "Choose a column grouping variable:",
                             choices = c(None='.', "Species", "competitor", "Treatment")),
                 
                 selectInput(inputId = "facet_row",
                             label = "Choose a row grouping variable:",
                             choices = c(None='.', "Species", "competitor", "Treatment")),
                 
                 radioButtons(inputId = "line",
                              label= "Include a best fit line?",
                              choices = c("no", "yes"))
                 
                 
               ),
               
               # Main panel for displaying outputs ----
               mainPanel(
                 textOutput('scatter'),
                 plotOutput('plot')
               )
             )),
    
    tabPanel("Boxplot", 
             # Sidebar layout with input and output definitions ----
             sidebarLayout(
               
               # Sidebar panel for inputs ----
               sidebarPanel(
                 
                 # Input: Selector for choosing dataset ----
                 textInput("title2", "Plot title"),
                 selectInput(inputId = "species2",
                             label = "Choose the target species:",
                             choices = c("All","Amsinckia", "Bromus", "Chia")),
                 checkboxGroupInput(inputId = 'pot2',
                                    label = "Check which pots to include",
                                    choices = unique(comp$group)),
                 selectInput(inputId = "x2",
                             label = "Choose x variable:",
                             choices = names(comp)),
                 textInput("xlab2", "x-axis label"),
                 selectInput(inputId = "y2",
                             label = "Choose y variable:",
                             choices = names(comp)),
                 textInput("ylab2", "y-axis label"),
                 
                 
                 selectInput(inputId = "color2",
                             label = "Choose a color grouping varialbe:",
                             choices = c("None", "Species", "competitor", "Treatment")),
                 
                 selectInput(inputId = "facet_col2",
                             label = "Choose a column grouping variable:",
                             choices = c(None='.', "Species", "competitor", "Treatment")),
                 
                 selectInput(inputId = "facet_row2",
                             label = "Choose a row grouping variable:",
                             choices = c(None='.', "Species", "competitor", "Treatment"))
                 
                 
               ),
               
               # Main panel for displaying outputs ----
               mainPanel(
                 textOutput('box'),
                 plotOutput('plot2')
               )
             )),
    tabPanel("Stats", 
             # Sidebar layout with input and output definitions ----
             sidebarLayout(
               
               # Sidebar panel for inputs ----
               sidebarPanel(
                 
                 # Input: Selector for choosing dataset ----
                 selectInput(inputId = "species3",
                             label = "Choose the target species:",
                             choices = c("All","Amsinckia", "Bromus", "Chia")),
                 checkboxGroupInput(inputId = 'pot3',
                                    label = "Check which pots to include",
                                    choices = unique(comp$group)),
                 selectInput(inputId = "y3",
                             label = "Choose response variable:",
                             choices = names(comp)),
                 selectInput(inputId = "x3a",
                             label = "Choose predictor variable:",
                             choices = names(comp)),
                 selectInput(inputId = "x3b",
                             label = "Choose another predictor variable:",
                             choices = c("None", names(comp)))
                 
                 
               ),
               
               # Main panel for displaying outputs ----
               mainPanel(
                 verbatimTextOutput("summary3")
               ))))
  
  
)


# Define server logic required  ----
server <- function(input, output) {
  
  # Return the requested dataset ----
  comp1 <- filter(comp, competitor !='none')
  datasetInput <- reactive({
    if(input$species!="All"){
      filter(comp1, Species==input$species)
    } else comp1
    
  })
  output$scatter <- renderText({ 
    "Create scatterplots to test your hypotheses about frequency dependence. \n"
  })

  output$plot <- renderPlot({
    
    p <- ggplot(datasetInput(), aes_string(x=input$x, y=input$y)) + 
      geom_point(size=3) +
      # ylab("dry biomass (g)") +
      theme_bw() +
      ggtitle(input$title) +
      theme(plot.title = element_text(size = 20, face = "bold"),
            axis.text=element_text(size=14),
            axis.title=element_text(size=14,face="bold")) +
      xlab(input$xlab) + ylab(input$ylab) +
      stat_fit_glance(method = 'lm', method.args = list(formula = y~x),
                      geom = 'text', aes(label = paste("p = ", signif(..p.value.., digits = 2), sep = "")),
                      label.y.npc = 1, label.x.npc = 0.25, size = 6) 
      # stat_fit_tb(method = "lm",
      #             method.args = list(formula = y~x),
      #             tb.vars = c(Parameter = "term",
      #                         Estimate = "estimate",
      #                         "italic(P)" = "p.value"),label.y.npc = .95, label.x.npc = 0.72, parse=T) 
    
    if (input$color != 'None')
      p <- p + aes_string(color=input$color)
    
    facets <- paste(input$facet_row, '~', input$facet_col)
    if (facets != '. ~ .')
      p <- p + facet_grid(facets)
    
    if (input$line == 'yes')
      p <- p + geom_smooth(method="lm")
    
    print(p)
    
  })
  
  # Return the requested dataset ----
  datasetInput2 <- reactive({
    if(input$species2!="All"){
      filter(comp, Species==input$species2)
    } else comp 
    
  })
  
  datasetInput2b <- reactive({
    filter(datasetInput2(), group%in%input$pot2)
  })
  

  output$box <- renderText({ 
    "Create boxplots to test your hypotheses about effects of competition and/or treatments."
  })

  output$plot2 <- renderPlot({
    p <- ggplot(datasetInput2b(), aes_string(x=input$x2, y=input$y2)) +
      geom_boxplot() +
      theme_bw() +
      ggtitle(input$title2) +
      theme(plot.title = element_text(size = 20, face = "bold"),
            axis.text=element_text(size=14),
            axis.title=element_text(size=14,face="bold")) +
      xlab(input$xlab2) + ylab(input$ylab2)

    if (input$color2 != 'None')
      p <- p + aes_string(fill=input$color2)

    facets <- paste(input$facet_row2, '~', input$facet_col2)
    if (facets != '. ~ .')
      p <- p + facet_grid(facets)

    print(p)
  })
  
  # Return the requested dataset ----
  datasetInput3 <- reactive({
    if(input$species3!="All"){
      filter(comp, Species==input$species3)
    } else comp 
    
  })
  
  datasetInput3b <- reactive({
    filter(datasetInput3(), group%in%input$pot3)
  })
  
  output$summary3 <- renderPrint({
    dat <- data.frame(datasetInput3b())

    if(input$x3b=='None'){
      dat1 <- dat[, c(input$x3a, input$y3)]
      names(dat1) <- c("x1", 'y')
      fit1 <- lm(dat1$y ~ dat1$x1)
      summary(fit1)
      anova(fit1)
      
    } else {
      dat2 <- dat[, c(input$x3a, input$y3, input$x3b)]
      names(dat2) <- c("x1", 'y', 'x2')
      fit2 <- lm(dat2$y ~ dat2$x1*dat2$x2)
      summary(fit2)
      anova(fit2)
      
      
    }
      
    
  })
  
  
}


shinyApp(ui = ui, server = server)
