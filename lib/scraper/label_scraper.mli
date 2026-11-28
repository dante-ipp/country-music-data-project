(** known album data to fetch *)
type known_label_data = {
  id : int;
  mbid : string;
}

(** ownership edge for a child company *)
type ownership_edge = {
  parent_mbid : string;
  parent_name : string;
  start_year : int option;
  end_year : int option;
}

(** label data to write *)
type label_data = {
  child_id : int;
  parents : ownership_edge list;
}

(** fetches the new data from musicbrainz for known label data *)
val get_label_data : known_label_data -> (ownership_edge list, string) result

(** fetches the known label data from the db *)
val get_known_labels : Sqlite3.db -> status : int -> known_label_data list

(** inserts the new label data into the db *)
val insert_label_data : Sqlite3.db -> label_data -> unit 

val set_label_scrape_status : Sqlite3.db -> label_id : int -> status : int -> unit