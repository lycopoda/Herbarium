library(shiny)
library(tidyverse)
library(magrittr)

#Load data
# people <- read_csv2("people.csv")
#species <- read_delim("../species.csv", delim = ";")
# specimen <- read_csv2("specimen.csv")

#Load from dropbox
# people <- openxlsx::read.xlsx("https://www.dropbox.com/s/byrhp4kzgiscm7r/people.xlsx?dl=1")
# species <- openxlsx::read.xlsx("https://www.dropbox.com/s/3u8hy7xjufqgzfl/species.xlsx?dl=1")
# specimen <- openxlsx::read.xlsx("https://www.dropbox.com/s/dur4g10y1tmrhk3/specimen.xlsx?dl=1")

people <- read.csv("https://www.dropbox.com/s/9peixi25lz9hjxl/people.csv?dl=1")
species <- read.csv2("https://www.dropbox.com/s/0cg5qnab78cb4ef/species.csv?dl=1")
specimen <- read.csv2("https://www.dropbox.com/s/mud8ybbdwx8n4rk/specimen.csv?dl=1")

# Load from Nextcloud

#Tabellen combineren
specimen %>%
  # mutate(date = as.Date(date)) %>% 
  mutate(code = as.integer(code)) %>%
  left_join(species, by="tropicos") %>% 
  left_join(people, by=c("collector" = "code")) %>% 
  mutate(collector = name) %>%
  select(-name) %>% 
  left_join(people, by=c("identifier" = "code")) %>% 
  mutate(identifier = name) %>%
  mutate(link = if_else(!is.na(link), 
                        paste0("<a href='", link,
                               "' target='_blank'> link</a>"),
                        link)) %>% 
  select(-name) -> mydata

mydata %<>% 
  unite(soortsnaam, genus, species, sep = " ") %>% 
  arrange(soortsnaam)

# Define UI 
ui <- fluidPage(
   
   # Application title
   titlePanel("Mossenherbarium Mark Smits"),
   
   #Selection box
   selectInput("select", label = h3("Selecteer soort"),
               choices = sort(mydata$soortsnaam)
               # choices = mydata$soortsnaam
               
#               hr(),
#               fluidRow(column(3, verbatimTextOutput("value"))
              ),
               

  mainPanel(
  h4("Specimen"),
  tableOutput("selection")
  )
)

server <- function(input, output) {
  output$selection <- renderTable({
    mydata %>% 
      filter(soortsnaam == input$select) %>% 
      select(code, date, location, habitat, link)
    }, sanitize.text.function = function(x) x) 
      
}

# Run the application 
shinyApp(ui = ui, server = server)

