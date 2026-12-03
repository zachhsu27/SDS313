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
      
      conditionalPanel(condition = "input.selectcategorical == 1", 
                       selectInput("selectcolor", label = h3("Select a color:"),
                                   choices = list("Salmon" = "salmon", "Orchid" = "orchid", "Turquoise" = "turquoise", "Sandy" = "sandybrown", "Sage" = "darkseagreen"),
                                   selected = "Salmon")),
      
      hr(),
      
      sliderInput("slider", label = h3("Number of bins:"), min = 0, 
                  max = 50, value = 24),
      
      hr(),
      
      conditionalPanel(condition = "input.selectcategorical == 2", 
                       radioButtons("genre_select", label = h3("Select a variable to see mean and standard deviation:"),
                                    choices = list("Country" = 1, "Electronic" = 2, "Hip-Hop" = 3, "Indie/alternative" = 4, "K-pop" = 5, "Latin" = 6, "Oldies/jazz" = 7, "Pop" = 8, "R&B" = 9, "Rock" = 10, "Other" = 11),
                                    selected = 1)),
      
      conditionalPanel(condition = "input.selectcategorical == 3", 
                       radioButtons("platform_select", label = h3("Select a variable to see mean and standard deviation:"),
                                    choices = list("Android" = 1, "Desktop" = 2, "iOS" = 3, "Television" = 4, "Website" = 5, "Other" = 6),
                                    selected = 1)),
      
      conditionalPanel(condition = "input.selectcategorical == 4", 
                       radioButtons("start_select", label = h3("Select a variable to see mean and standard deviation:"),
                                    choices = list("App starting" = 1, "Back button" = 2, "Click song" = 3, "Forward button" = 4, "Play button" = 5, "Remote" = 6, "Switched video to audio" = 7, "Track done" = 8, "Track error" = 9, "Unknown" = 10),
                                    selected = 1)),
      
      conditionalPanel(condition = "input.selectcategorical == 5", 
                       radioButtons("end_select", label = h3("Select a variable to see mean and standard deviation:"),
                                    choices = list("Back button" = 1, "End of song" = 2, "Forward button" = 3, "Logout" = 4, "Remote" = 5, "Switched to video" = 6, "Track done" = 7, "Track error" = 8, "Unexpected exit" = 9, "Unexpected exit while paused" = 10, "Unknown" = 11),
                                    selected = 1)),
      
      hr(),
      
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
      if (input$selectcategorical == 5) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = ms_played, fill = reason_end), alpha = 0.5, bins = input$slider) + labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by reason for song ending"))
      }
    }
    
    if (input$selectnumeric == 2) {
      if (input$selectcategorical == 1) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = hour(time)), bins = input$slider, fill = input$selectcolor) + labs(x = "Hour Played", y = "Frequency", title = "What hour each song was played"))
      }
      if (input$selectcategorical == 2) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = hour(time), fill = genre), alpha = 0.5, bins = input$slider) + labs(x = "Hour Played", y = "Frequency", title = "Hour song was played sorted by genre"))
      }
      if (input$selectcategorical == 3) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = hour(time), fill = platform), alpha = 0.5, bins = input$slider) + labs(x = "Hour Played", y = "Frequency", title = "Hour song was played sorted by platform"))
      }
      if (input$selectcategorical == 4) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = hour(time), fill = reason_start), alpha = 0.5, bins = input$slider) + labs(x = "Hour Played", y = "Frequency", title = "Hour song was played sorted by reason for song starting"))
      }
      if (input$selectcategorical == 5) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = hour(time), fill = reason_end), alpha = 0.5, bins = input$slider) + labs(x = "Hour Played", y = "Frequency", title = "Hour song was played sorted by reason for song ending"))
      }
    }
    
    if (input$selectnumeric == 3) {
      if (input$selectcategorical == 1) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = date), bins = input$slider, fill = input$selectcolor) + labs(x = "Date Played", y = "Frequency", title = "What date each song was played"))
      }
      if (input$selectcategorical == 2) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = date, fill = genre), alpha = 0.5, bins = input$slider) + labs(x = "Date Played", y = "Frequency", title = "Date song was played sorted by genre"))
      }
      if (input$selectcategorical == 3) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = date, fill = platform), alpha = 0.5, bins = input$slider) + labs(x = "Date Played", y = "Frequency", title = "Date song was played sorted by platform"))
      }
      if (input$selectcategorical == 4) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = date, fill = reason_start), alpha = 0.5, bins = input$slider) + labs(x = "Date Played", y = "Frequency", title = "Date song was played sorted by reason for song starting"))
      }
      if (input$selectcategorical == 5) {
        print(ggplot(spotify_clean) + geom_histogram(aes(x = date, fill = reason_end), alpha = 0.5, bins = input$slider) + labs(x = "Date Played", y = "Frequency", title = "Date song was played sorted by reason for song ending"))
      }
    }
  })
  
  output$mean = renderText ({
    if(input$checkmean == TRUE) {
      if (input$selectnumeric == 1) {
        if (input$selectcategorical == 1) {
          paste("The mean is:", round(mean(spotify_clean$ms_played), 2), "milliseconds")
        }
        else if (input$selectcategorical == 2) {
          if(input$genre_select == 1) {
            paste("The mean for country songs is:", round(mean(filter(spotify_clean, genre == "country")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 2) {
            paste("The mean for electronic songs is:", round(mean(filter(spotify_clean, genre == "electronic")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 3) {
            paste("The mean for hip-hop songs is:", round(mean(filter(spotify_clean, genre == "hip-hop")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 4) {
            paste("The mean for indie/alternative songs is:", round(mean(filter(spotify_clean, genre == "indie/alt")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 5) {
            paste("The mean for k-pop songs is:", round(mean(filter(spotify_clean, genre == "k-pop")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 6) {
            paste("The mean for latin songs is:", round(mean(filter(spotify_clean, genre == "latin")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 7) {
            paste("The mean for jazz songs is:", round(mean(filter(spotify_clean, genre == "oldies/jazz")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 8) {
            paste("The mean for pop songs is:", round(mean(filter(spotify_clean, genre == "pop")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 9) {
            paste("The mean for R&B songs is:", round(mean(filter(spotify_clean, genre == "r&b")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 10) {
            paste("The mean for rock songs is:", round(mean(filter(spotify_clean, genre == "rock")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$genre_select == 11) {
            paste("The mean for other songs is:", round(mean(filter(spotify_clean, genre == "other")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
        }
        
        else if (input$selectcategorical == 3) {
          if(input$platform_select == 1) {
            paste("The mean for songs listened on android is:", round(mean(filter(spotify_clean, platform == "android")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$platform_select == 2) {
            paste("The mean for songs listened on desktop is:", round(mean(filter(spotify_clean, platform == "desktop")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$platform_select == 3) {
            paste("The mean for songs listened on iOS is:", round(mean(filter(spotify_clean, platform == "ios")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$platform_select == 4) {
            paste("The mean for songs listened on television is:", round(mean(filter(spotify_clean, platform == "tv")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$platform_select == 5) {
            paste("The mean for songs listened on website is:", round(mean(filter(spotify_clean, platform == "web")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$platform_select == 6) {
            paste("The mean for songs listened on other is:", round(mean(filter(spotify_clean, platform == "other")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
        }
        else if (input$selectcategorical == 4) {
          if(input$start_select == 1) {
            paste("The mean for songs starting because of the app loading is:", round(mean(filter(spotify_clean, reason_start == "appload")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 2) {
            paste("The mean for songs starting because of the back button is:", round(mean(filter(spotify_clean, reason_start == "backbtn")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 3) {
            paste("The mean for songs starting because of clicking the song is:", round(mean(filter(spotify_clean, reason_start == "clickrow")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 4) {
            paste("The mean for songs starting because of the forward button is:", round(mean(filter(spotify_clean, reason_start == "fwdbtn")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 5) {
            paste("The mean for songs starting because of clicking the play button is:", round(mean(filter(spotify_clean, reason_start == "playbtn")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 6) {
            paste("The mean for songs starting because of starting from another device is:", round(mean(filter(spotify_clean, reason_start == "remote")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 7) {
            paste("The mean for songs starting because of switching from video to audio is:", round(mean(filter(spotify_clean, reason_start == "switched-to-audio")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 8) {
            paste("The mean for songs starting because of previous track finishing is:", round(mean(filter(spotify_clean, reason_start == "trackdone")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 9) {
            paste("The mean for songs starting because of previous track had an error is:", round(mean(filter(spotify_clean, reason_start == "trackerror")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
          else if(input$start_select == 10) {
            paste("The mean for songs starting because of an unknown reason is:", round(mean(filter(spotify_clean, reason_start == "unknown")$ms_played, na.rm = TRUE), 2), "milliseconds")
          }
        }
        else if (input$selectcategorical == 5) {
          paste("The mean is:", round(mean(spotify_clean$ms_played), 2), "milliseconds")
        }
      }
    }
  })
  
  output$sd = renderText ({
    if(input$checksd == TRUE) {
      if (input$selectnumeric == 1) {
        if (input$selectcategorical == 1) {
          paste("The standard deviation is:", round(sd(spotify_clean$ms_played), 2), "milliseconds")
        }
      }
    }
  })
  
  
}


shinyApp(ui = ui, server = server)
