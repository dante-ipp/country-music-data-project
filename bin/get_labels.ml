open Core
open Stdio
open Music_scaper_lib.Label_scraper

let db = Sqlite3.db_open "data/music_data.db"

let rec scrape_all () =
  match get_known_labels db ~status:0 with
  | [] -> ()
  | lst ->
      List.iter lst ~f:(fun label ->
        match get_label_data label with
        | Ok parents ->
            (try
               insert_label_data db { child_id = label.id; parents };
               set_label_scrape_status db ~label_id:label.id ~status:1;
               printf " [+] Inserted %d parent(s) for %s\n%!"
                 (List.length parents) label.mbid
             with e ->
               set_label_scrape_status db ~label_id:label.id ~status:2;
               printf " [!] Exception inserting %s: %s\n%!"
                 label.mbid (Exn.to_string e))
        | Error err_msg ->
            set_label_scrape_status db ~label_id:label.id ~status:2;
            printf " [!] Error scraping %s: %s\n%!" label.mbid err_msg);
      scrape_all ()

let () =
  scrape_all ();
  ignore (Sqlite3.db_close db);
  printf "Done\n%!"
