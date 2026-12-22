library(jsonlite)
library(dplyr)
library(lubridate)
library(purrr)

person_dirs <- list.dirs(".", full.names = TRUE, recursive = FALSE)
person_dirs <- person_dirs[!basename(person_dirs) %in% c("data_clean", "www", ".git", ".Rproj.user")]
# divides "dane" into directories one for each person
person_dirs <- list.dirs(person_dirs[[1]], full.names = TRUE, recursive = FALSE)

read_person_spotify <- function(dir_path) {
  person_name <- basename(dir_path)
  json_files <- list.files(
    dir_path,
    pattern = "^Streaming_History_Audio.*\\.json$",
    full.names = TRUE,
    recursive = TRUE
  )
  
  if (length(json_files) == 0) return(tibble())
  
  map_dfr(json_files, function(f) {
    raw <- fromJSON(f)
    ts_utc <- ymd_hms(raw$ts, tz = "UTC")
    ts_local <- with_tz(ts_utc, tzone = "Europe/Warsaw")
    
    tibble(
      person_id = person_name,
      ts_local = ts_local,
      date_local = as.Date(ts_local),
      hour_local = hour(ts_local),
      min_played = as.numeric(raw$ms_played) / 60000,
      song_name = raw$master_metadata_track_name,
      artist_name = raw$master_metadata_album_artist_name
    )
  })
}

spotify_all <- map_dfr(person_dirs, read_person_spotify) %>%
  filter(!is.na(date_local), !is.na(hour_local), min_played > 0)

dir.create("data_clean", showWarnings = FALSE, recursive = TRUE)
saveRDS(spotify_all, "data_clean/spotify_all.rds")
