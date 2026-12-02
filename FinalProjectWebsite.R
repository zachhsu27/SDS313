#
# SDS 313 - Project 2
#

library(tidyverse)
library(shiny)
library(bslib)
library(hms)

spotify = read_csv("spotify_streaming_history_combined.csv")

spotify = select(spotify, -(ip_addr))
spotify = mutate(spotify, platform = case_when(str_detect(tolower(platform), "^web_player|^chrome") ~ "web", str_detect(tolower(platform), "^ios") ~ "ios", str_detect(tolower(platform), "^android") ~ "android", str_detect(tolower(platform), "^partner") ~ "tv", str_detect(tolower(platform), "^(osx|windows|linux)$") ~ "desktop", TRUE ~ "other"), ts = as_datetime(ts), date = as.Date(ts), time = as_hms(ts))

genres = read_csv("artist_genres.csv")
genres = select(genres, -(plays))
spotify = left_join(spotify, genres, "master_metadata_album_artist_name")
spotify = rename(spotify, "track_name" = "master_metadata_track_name", "artist_name" = "master_metadata_album_artist_name", "album_name" = "master_metadata_album_album_name", "genre" = "genre_simple", "country_listened_in" = "conn_country")
spotify = select(spotify, -(episode_name:audiobook_chapter_title))

spotify_clean = select(spotify, platform:ms_played, artist_name:album_name, date, time, genre, reason_start:reason_end)




ui = fluidPage (
  theme = bs_theme(bootswatch = "morph"),
  
  titlePanel("SDS 313 Final Project - Spotify Streaming Data"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("selectnumeric", label = h3("Select a numeric variable:"),
                  choices = list("Milliseconds Played" = 1, "Hour" = 2, "Date" = 3), 
                  selected = 1  
      ),
      
      ("Select a numeric variable from above"),
      hr(),
      
      selectInput("selectcategorical", label = h3("Select a categorical variable:"),
                  choices = list("None" = 1, "Genre" = 2, "Platform" = 3, "Reason Start" = 4, "Reason End" = 5),
                  selected = 1
      ),
      
      ("Optionally, select a categorical variable from above"),
      hr(),
      
      sliderInput("slider", label = h3("Number of bins:"), min = 0, 
                  max = 50, value = 25),
      
      conditionalPanel(condition = "input.selectcategorical == 1", 
                       selectInput("selectcolor", label = h3("Select a color:"),
                                   choices = list("Salmon" = "salmon", "Orchid" = "orchid", "Turquoise" = "turquoise", "Sandy" = "sandybrown", "Sage" = "darkseagreen"),
                                   selected = "Salmon")),
      
      checkboxInput("checkmean", label = "Display Mean", value = FALSE),
      
      checkboxInput("checksd", label = "Display Standard Deviation", value = FALSE)

      
      
    ),
    mainPanel(
      plotOutput("distPlot"),
      hr(),
      fluidRow(textOutput("mean")),
      fluidRow(textOutput("sd"))
    )
  )
  
)





server = function(input, output) {
  options(scipen = 999)

  output$distPlot = renderPlot({
    if (input$selectnumeric == 1) {
      if (input$selectcategorical == 1) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = ms_played), bins = input$slider, fill = input$selectcolor) + labs(x = "Milliseconds Played", y = "Frequency", title = "How long each song was played in milliseconds"))
      }
      if (input$selectcategorical == 2) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = ms_played, fill = genre), alpha = 0.5, bins = input$slider) + labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by genre"))
      }
      if (input$selectcategorical == 3) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = ms_played, fill = platform), alpha = 0.5, bins = input$slider) + labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by platform"))
      }
      if (input$selectcategorical == 4) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = ms_played, fill = reason_start), alpha = 0.5, bins = input$slider) + labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by reason for song starting"))
      }
    }
    
    if (input$selectnumeric == 2 && input$selectcategorical == 1) {
      print(ggplot(spotify_clean) + geom_histogram(aes(x = hour(time)), bins = input$slider, fill = input$selectcolor) + labs(x = "Hour Played", y = "Frequency", title = "What hour each song was played"))
    }
    
    if (input$selectnumeric == 3 && input$selectcategorical == 1) {
      print(ggplot(spotify_clean) + geom_histogram(aes(x = date), bins = input$slider, fill = input$selectcolor) + labs(x = "Date Played", y = "Frequency", title = "What date each song was played"))
    }
  })
}


shinyApp(ui = ui, server = server)
