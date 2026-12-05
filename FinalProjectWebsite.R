#
# SDS 313 - Project 2
#

library(tidyverse)
library(shiny)
library(bslib)
library(hms)
library(rsconnect)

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
      
      ("Optionally, select a categorical variable from above. If you select a categorical variable you won't be able to choose a color for the graph"),
      hr(),
      
      conditionalPanel(condition = "input.selectcategorical == 1", 
                       selectInput("selectcolor", label = h3("Select a color:"),
                                   choices = list("Salmon" = "salmon", "Orchid" = "orchid", "Turquoise" = "turquoise", "Sandy" = "sandybrown", "Sage" = "darkseagreen"),
                                   selected = "Salmon")),
      conditionalPanel(condition = "input.selectcategorical == 2",
                       selectInput("genre_graph", label = h3("Select a variable to graph:"),
                                   choices = list("All genres" = 1, "Country" = 2, "Electronic" = 3, "Hip-Hop" = 4, "Indie/alternative" = 5, "K-pop" = 6, "Latin" = 7, "Oldies/jazz" = 8, "Pop" = 9, "R&B" = 10, "Rock" = 11, "Other" = 12),
                                   selected = 1)),
      conditionalPanel(condition = "input.selectcategorical == 3",
                       selectInput("platform_graph", label = h3("Select a variable to graph:"),
                                   choices = list("All platforms" = 1, "Android" = 2, "Desktop" = 3, "iOS" = 4, "Television" = 5, "Website" = 6, "Other" = 7),
                                   selected = 1)),
      conditionalPanel(condition = "input.selectcategorical == 4",
                       selectInput("start_graph", label = h3("Select a variable to graph:"),
                                   choices = list("All start reasons" = 1, "App starting" = 2, "Back button" = 3, "Click song" = 4, "Forward button" = 5, "Play button" = 6, "Remote" = 7, "Switched video to audio" = 8, "Track done" = 9, "Track error" = 10, "Unknown" = 11),
                                   selected = 1)),
      conditionalPanel(condition = "input.selectcategorical == 5",
                       selectInput("end_graph", label = h3("Select a variable to graph:"),
                                   choices = list("All end reasons" = 1, "Back button" = 2, "End of song" = 3, "Forward button" = 4, "Logout" = 5, "Remote" = 6, "Switched to video" = 7, "Track done" = 8, "Track error" = 9, "Unexpected exit" = 10, "Unexpected exit while paused" = 11, "Unknown" = 12),
                                   selected = 1)),
      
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
    graph_data = spotify_clean
  
    if (input$selectcategorical == 2) {
      if (input$genre_graph != 1) {
        genres = c("country", "electronic", "hip-hop", "indie/alt",
                   "k-pop", "latin", "oldies/jazz", "pop", "r&b", "rock", "other")
        selected_genre = genres[as.integer(input$genre_graph) - 1]
        graph_data = filter(spotify_clean, genre == selected_genre)
      }
    }
    
    if (input$selectcategorical == 3) {
      if (input$platform_graph != 1) {
        platforms = c("android", "desktop", "ios", "tv", "web", "other")
        selected_platform = platforms[as.integer(input$platform_graph) - 1]
        graph_data = filter(spotify_clean, platform == selected_platform)
      }
    }
    
    if (input$selectcategorical == 4) {
      if (input$start_graph != 1) {
        start_reasons = c("appload", "backbtn", "clickrow", "fwdbtn", "playbtn",
                          "remote", "switched-to-audio", "trackdone", "trackerror", "unknown")
        selected_start = start_reasons[as.integer(input$start_graph) - 1]
        graph_data = filter(spotify_clean, reason_start == selected_start)
      }
    }
    
    if (input$selectcategorical == 5) {
      if (input$end_graph != 1) {
        end_reasons = c("backbtn", "endplay", "fwdbtn", "logout", "remote",
                        "switched-to-video", "trackdone", "trackerror",
                        "unexpected-exit", "unexpected-exit-while-paused", "unknown")
        selected_end = end_reasons[as.integer(input$end_graph) - 1]
        graph_data = filter(spotify_clean, reason_end == selected_end)
      }
    }

    if (input$selectnumeric == 1) {
      if (input$selectcategorical == 1) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = ms_played), bins = input$slider, fill = input$selectcolor) +
                labs(x = "Milliseconds Played", y = "Frequency", title = "How long each song was played in milliseconds"))
      }
      if (input$selectcategorical == 2) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = ms_played, fill = genre), alpha = 0.5, bins = input$slider) +
                labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by genre"))
      }
      if (input$selectcategorical == 3) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = ms_played, fill = platform), alpha = 0.5, bins = input$slider) +
                labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by platform"))
      }
      if (input$selectcategorical == 4) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = ms_played, fill = reason_start), alpha = 0.5, bins = input$slider) +
                labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by reason for song starting"))
      }
      if (input$selectcategorical == 5) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = ms_played, fill = reason_end), alpha = 0.5, bins = input$slider) +
                labs(x = "Milliseconds Played", y = "Frequency", title = "Milliseconds played sorted by reason for song ending"))
      }
    }

    if (input$selectnumeric == 2) {
      if (input$selectcategorical == 1) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = hour(time)), bins = input$slider, fill = input$selectcolor) +
                labs(x = "Hour Played", y = "Frequency", title = "What hour each song was played"))
      }
      if (input$selectcategorical == 2) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = hour(time), fill = genre), alpha = 0.5, bins = input$slider) +
                labs(x = "Hour Played", y = "Frequency", title = "Hour played sorted by genre"))
      }
      if (input$selectcategorical == 3) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = hour(time), fill = platform), alpha = 0.5, bins = input$slider) +
                labs(x = "Hour Played", y = "Frequency", title = "Hour played sorted by platform"))
      }
      if (input$selectcategorical == 4) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = hour(time), fill = reason_start), alpha = 0.5, bins = input$slider) +
                labs(x = "Hour Played", y = "Frequency", title = "Hour played sorted by reason for song starting"))
      }
      if (input$selectcategorical == 5) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = hour(time), fill = reason_end), alpha = 0.5, bins = input$slider) +
                labs(x = "Hour Played", y = "Frequency", title = "Hour played sorted by reason for song ending"))
      }
    }

    if (input$selectnumeric == 3) {
      date_values = graph_data[["date"]]
      if (is.null(date_values)) {
        date_values = graph_data$time
      }
      graph_data$play_date = as.Date(as.character(date_values), format = "%Y-%m-%d")
      
      if (input$selectcategorical == 1) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = play_date), bins = input$slider, fill = input$selectcolor) +
                labs(x = "Date Played", y = "Frequency", title = "What date each song was played"))
      }
      if (input$selectcategorical == 2) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = play_date, fill = genre), alpha = 0.5, bins = input$slider) +
                labs(x = "Date Played", y = "Frequency", title = "Date played sorted by genre"))
      }
      if (input$selectcategorical == 3) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = play_date, fill = platform), alpha = 0.5, bins = input$slider) +
                labs(x = "Date Played", y = "Frequency", title = "Date played sorted by platform"))
      }
      if (input$selectcategorical == 4) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = play_date, fill = reason_start), alpha = 0.5, bins = input$slider) +
                labs(x = "Date Played", y = "Frequency", title = "Date played sorted by reason for song starting"))
      }
      if (input$selectcategorical == 5) {
        print(ggplot(graph_data) +
                geom_histogram(aes(x = play_date, fill = reason_end), alpha = 0.5, bins = input$slider) +
                labs(x = "Date Played", y = "Frequency", title = "Date played sorted by reason for song ending"))
      }
    }
  })
  
  output$mean = renderText({
    req(input$checkmean, input$selectnumeric, input$selectcategorical)
    
    selected_data = spotify_clean
    description = "The mean is:"
    
    if (input$selectcategorical == "2") {
      req(input$genre_select)
      
      genres = c("country", "electronic", "hip-hop", "indie/alt",
                 "k-pop", "latin", "oldies/jazz", "pop", "r&b",
                 "rock", "other")
      
      genre_labels = c("country", "electronic", "hip-hop", "indie/alternative",
                       "k-pop", "latin", "jazz", "pop", "R&B",
                       "rock", "other")
      
      choice = as.integer(input$genre_select)
      selected_genre = genres[choice]
      selected_data = filter(spotify_clean, genre == selected_genre)
      description = paste("The mean for", genre_labels[choice], "songs is:")
      
    } 
    else if (input$selectcategorical == "3") {
      req(input$platform_select)
      
      platforms = c("android", "desktop", "ios", "tv", "web", "other")
      platform_labels = c("android", "desktop", "iOS", "television", "website", "other")
      
      choice = as.integer(input$platform_select)
      selected_platform = platforms[choice]
      selected_data = filter(spotify_clean, platform == selected_platform)
      description = paste("The mean for songs listened on", platform_labels[choice], "is:")
      
    } 
    else if (input$selectcategorical == "4") {
      req(input$start_select)
      
      start_reasons = c("appload", "backbtn", "clickrow", "fwdbtn",
                        "playbtn", "remote", "switched-to-audio",
                        "trackdone", "trackerror", "unknown")
      
      start_labels = c("the app loading",
                       "the back button",
                       "clicking the song",
                       "the forward button",
                       "clicking the play button",
                       "starting from another device",
                       "switching from video to audio",
                       "previous track finishing",
                       "previous track had an error",
                       "an unknown reason")
      
      choice = as.integer(input$start_select)
      selected_reason = start_reasons[choice]
      selected_data = filter(spotify_clean, reason_start == selected_reason)
      description = paste("The mean for songs starting because of", start_labels[choice], "is:")
      
    } 
    else if (input$selectcategorical == "5") {
      req(input$end_select)
      
      end_reasons = c("backbtn", "endplay", "fwdbtn", "logout", "remote",
                      "switched-to-video", "trackdone", "trackerror",
                      "unexpected-exit", "unexpected-exit-while-paused",
                      "unknown")
      
      end_labels = c("the back button",
                     "playback stopping",
                     "the forward button",
                     "logging out",
                     "ending from another device",
                     "switching from audio to video",
                     "the track finishing",
                     "a track error",
                     "an unexpected exit",
                     "an unexpected exit while paused",
                     "an unknown reason")
      
      choice = as.integer(input$end_select)
      selected_reason = end_reasons[choice]
      selected_data = filter(spotify_clean, reason_end == selected_reason)
      description = paste("The mean for songs ending because of", end_labels[choice], "is:")
      }
    if (input$selectnumeric == 1) {
      mean_ms = round(mean(selected_data$ms_played, na.rm = TRUE), 2)
      paste(description, mean_ms, "milliseconds")
      
    } 
    else if (input$selectnumeric == 2) {
      mean_hour = round(mean(hour(selected_data$time), na.rm = TRUE), 2)
      paste(description, mean_hour, "on a 24-hour clock")
      
    } 
    else if (input$selectnumeric == 3) {
      mean_date = mean(selected_data$date, na.rm = TRUE)
      paste(description, format(mean_date, "%B %d, %Y"))
    }
  })
  
  output$sd = renderText({
    req(input$checksd, input$selectnumeric, input$selectcategorical)
    
    selected_data = spotify_clean
    description = "The standard deviation is:"
    
    if (input$selectcategorical == "2") {
      req(input$genre_select)
      
      genres = c("country", "electronic", "hip-hop", "indie/alt",
                 "k-pop", "latin", "oldies/jazz", "pop", "r&b",
                 "rock", "other")
      
      genre_labels = c("country", "electronic", "hip-hop", "indie/alternative",
                       "k-pop", "latin", "jazz", "pop", "R&B",
                       "rock", "other")
      
      choice = as.integer(input$genre_select)
      selected_genre = genres[choice]
      selected_data = filter(spotify_clean, genre == selected_genre)
      description = paste("The standard deviation for", genre_labels[choice], "songs is:")
      
    } 
    else if (input$selectcategorical == "3") {
      req(input$platform_select)
      
      platforms = c("android", "desktop", "ios", "tv", "web", "other")
      platform_labels = c("android", "desktop", "iOS", "television", "website", "other")
      
      choice = as.integer(input$platform_select)
      selected_platform = platforms[choice]
      selected_data = filter(spotify_clean, platform == selected_platform)
      description = paste("The standard deviation for songs listened on",
                          platform_labels[choice], "is:")
      
    } 
    else if (input$selectcategorical == "4") {
      req(input$start_select)
      
      start_reasons = c("appload", "backbtn", "clickrow", "fwdbtn",
                        "playbtn", "remote", "switched-to-audio",
                        "trackdone", "trackerror", "unknown")
      
      start_labels = c("the app loading",
                       "the back button",
                       "clicking the song",
                       "the forward button",
                       "clicking the play button",
                       "starting from another device",
                       "switching from video to audio",
                       "previous track finishing",
                       "previous track had an error",
                       "an unknown reason")
      
      choice = as.integer(input$start_select)
      selected_reason = start_reasons[choice]
      selected_data = filter(spotify_clean, reason_start == selected_reason)
      description = paste("The standard deviation for songs starting because of",
                          start_labels[choice], "is:")
      
    } 
    else if (input$selectcategorical == "5") {
      req(input$end_select)
      
      end_reasons = c("backbtn", "endplay", "fwdbtn", "logout", "remote",
                      "switched-to-video", "trackdone", "trackerror",
                      "unexpected-exit", "unexpected-exit-while-paused",
                      "unknown")
      
      end_labels = c("the back button",
                     "playback stopping",
                     "the forward button",
                     "logging out",
                     "ending from another device",
                     "switching from audio to video",
                     "the track finishing",
                     "a track error",
                     "an unexpected exit",
                     "an unexpected exit while paused",
                     "an unknown reason")
      
      choice = as.integer(input$end_select)
      selected_reason = end_reasons[choice]
      selected_data = filter(spotify_clean, reason_end == selected_reason)
      description = paste("The standard deviation for songs ending because of",
                          end_labels[choice], "is:")
    }
    
    if (input$selectnumeric == "1") {
      values = selected_data$ms_played
      units = "milliseconds"
      
    } 
    else if (input$selectnumeric == "2") {
      values = hour(selected_data$time)
      units = "hours"
      
    } 
    else if (input$selectnumeric == "3") {
      date_values = selected_data[["date"]]
      
      if (is.null(date_values)) {
        date_values = selected_data[["time"]]
      }
      
      date_text = substr(as.character(date_values), 1, 10)
      dates = as.Date(date_text, format = "%Y-%m-%d")
      values = as.numeric(dates)
      units = "days"
    }
    sd = round(sd(values, na.rm = TRUE), 2)
    paste(description, sd, units)
  })
}

shinyApp(ui = ui, server = server)
