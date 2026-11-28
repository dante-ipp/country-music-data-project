type scraped_album = {
  title : string;
  artists : string list;
  release_year : int;
}

(** [scrape_years ~start_year ~end_year] fetches Billboard Top Country Albums
    #1 chart pages from Wikipedia for [start_year..end_year], deduplicates
    entries, and follows each album's Wikipedia link to extract its release year. *)
val scrape_years : start_year:int -> end_year:int -> scraped_album list

(** [write_scraped_albums db albums] inserts any new artists and albums into
    [db] inside a single transaction, setting [scrape_status = 0] for downstream
    MusicBrainz scraping. *)
val write_scraped_albums : Sqlite3.db -> scraped_album list -> unit