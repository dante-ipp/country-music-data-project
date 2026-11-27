open Core
open Stdio
open Music_scaper_lib.Wiki_scraper

let db = Sqlite3.db_open "data/music_data.db"

let () =
  let albums = scrape_years ~start_year:1964 ~end_year:2026 in
  write_scraped_albums db albums;

printf "Done!";
ignore (Sqlite3.db_close db);