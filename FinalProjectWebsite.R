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
      selectInput("selectnumeric", label = h3 ("Select a numeric variable"),
                  choices = list("Milliseconds Played" = 1, "Hour" = 2, "Date" = 3), 
                  selected = 1  
      ),
      
      selectInput("selectcategorical", label = h3("Select a categorical variable"),
                  choices = list("None" = 1, "Genre" = 2, "Platform" = 3, "Reason Start" = 4, "Reason End" = 5),
                  selected = 1
      )
      
      
    ),
    mainPanel(
      
    )
  )
  
)





server = function(input, output) {
  
}


shinyApp(ui = ui, server = server)