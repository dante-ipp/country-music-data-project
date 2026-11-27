open Core

type chart_entry = {
  title : string;
  artists : string list;
  wiki_page : string option;
  chart_year : int;
}

type scraped_album = {
  title : string;
  artists : string list;
  release_year : int;
}

let user_agent_header =
  ( "User-Agent",
    "CountryMusicScraper/1.0 (https://github.com/dante-ipp/country-music-data-project)" )

let footnote_re = Re.Pcre.regexp {|\[.*?\]|[†*#]|}
let year_re = Re.Pcre.regexp {|\b(19\d\d|20\d\d)\b|}
let released_line_re = Re.Pcre.regexp ~flags:[ `CASELESS ] {|\|\s*released\s*=\s*([^\n]+)|}

let clean_text s =
  Re.replace_string footnote_re ~by:"" s |> String.strip

let chart_page_title year =
  if year <= 1967 then
    sprintf "List_of_Hot_Country_Albums_number_ones_of_%d" year
  else if year <= 1979 then
    sprintf "List_of_Top_Country_LP's_number_ones_of_%d" year
  else if year <= 1983 then
    sprintf "List_of_Top_Country_LPs_number_ones_of_%d" year
  else
    sprintf "List_of_Top_Country_Albums_number_ones_of_%d" year

let retry_after_seconds headers ~attempt =
  let fallback = 15 * attempt in
  List.find_map headers ~f:(fun (k, v) ->
      if String.equal (String.lowercase k) "retry-after" then
        (fun s -> Option.try_with (fun () -> Int.of_string s)) (String.strip v)
      else None)
  |> Option.value ~default:fallback

let rec get_wiki_json ?(attempts = 3) params =
  let url =
    Uri.make ~scheme:"https" ~host:"en.wikipedia.org" ~path:"/w/api.php" ~query:params ()
    |> Uri.to_string
  in
  match Ezcurl.get ~headers:[ user_agent_header ] ~url () with
  | Ok response when response.code = 200 -> (
      try
        let json = Yojson.Basic.from_string response.body in
        let open Yojson.Basic.Util in
        match json |> member "error" with
        | `Null -> Ok json
        | err ->
            let info =
              err |> member "info" |> to_string_option
              |> Option.value ~default:"Unknown API error"
            in
            Error (sprintf "MediaWiki API Error: %s" info)
      with exn ->
        Error (sprintf "JSON parse error: %s" (Exn.to_string exn)))
  | Ok response when (response.code = 503 || response.code = 429) && attempts > 1 ->
      let wait = retry_after_seconds response.headers ~attempt:(4 - attempts) in
      printf "  [~] Wikipedia busy (%d). Retrying in %ds... (%d attempts left)\n%!"
        response.code wait (attempts - 1);
      Core_unix.sleep wait;
      get_wiki_json ~attempts:(attempts - 1) params
  | Ok response ->
      Error (sprintf "HTTP Error: %d - %s" response.code response.body)
  | Error (_, error_msg) when attempts > 1 ->
      printf "  [~] Network error (%s). Retrying in 5s... (%d attempts left)\n%!"
        error_msg (attempts - 1);
      Core_unix.sleep 5;
      get_wiki_json ~attempts:(attempts - 1) params
  | Error (_, error_msg) ->
      Error (sprintf "Curl failed: %s" error_msg)

let fetch_wiki_html ?(attempts = 3) ?section page_title =
  let params =
    [
      ("action", [ "parse" ]);
      ("page", [ page_title ]);
      ("prop", [ "text" ]);
      ("redirects", [ "1" ]);
      ("format", [ "json" ]);
    ]
    @ match section with Some s -> [ ("section", [ Int.to_string s ]) ] | None -> []
  in
  match get_wiki_json ~attempts params with
  | Error e -> Error (sprintf "(%s) %s" page_title e)
  | Ok json -> (
      try
        let open Yojson.Basic.Util in
        Ok (json |> member "parse" |> member "text" |> member "*" |> to_string)
      with exn ->
        Error (sprintf "Missing HTML field (%s): %s" page_title (Exn.to_string exn)))

let extract_wiki_page td =
  let open Soup in
  match td $? "a" with
  | None -> None
  | Some a -> (
      match attribute "class" a with
      | Some cls when String.is_substring cls ~substring:"new" -> None
      | _ -> (
          match attribute "href" a with
          | Some href when String.is_prefix href ~prefix:"/wiki/" ->
              Some (String.drop_prefix href 6 |> Uri.pct_decode)
          | _ -> None))

let extract_artists artist_td =
  let open Soup in
  let linked =
    artist_td $$ "a"
    |> to_list
    |> List.filter_map ~f:(fun a ->
           let name = trimmed_texts a |> String.concat ~sep:" " |> clean_text in
           if String.is_empty name then None else Some name)
  in
  if not (List.is_empty linked) then linked
  else
    let fallback = trimmed_texts artist_td |> String.concat ~sep:" " |> clean_text in
    if String.is_empty fallback then [] else [ fallback ]

let parse_chart_year year html =
  let open Soup in
  let soup = parse html in
  match soup $? "table.wikitable" with
  | None -> []
  | Some table ->
      let rows = table $$ "tr" |> to_list in
      let spans = Array.create ~len:3 (0, None) in
      List.filter_map rows ~f:(fun tr ->
          let tds = tr $$ "td" |> to_list in
          if List.is_empty tds then None
          else
            let td_ref = ref tds in
            let row_cells = Array.create ~len:3 None in
            for col = 0 to 2 do
              let rem, prev_cell = spans.(col) in
              if rem > 0 then (
                row_cells.(col) <- prev_cell;
                spans.(col) <- (rem - 1, prev_cell))
              else
                match !td_ref with
                | td :: rest ->
                    td_ref := rest;
                    row_cells.(col) <- Some td;
                    let rs =
                      attribute "rowspan" td
                      |> Option.bind ~f:(fun s -> Option.try_with (fun () -> Int.of_string s))
                      |> Option.value ~default:1
                    in
                    if rs > 1 then spans.(col) <- (rs - 1, Some td)
                | [] -> ()
            done;
            match row_cells.(0), row_cells.(1) with
            | Some album_td, Some artist_td ->
                let title = trimmed_texts album_td |> String.concat ~sep:" " |> clean_text in
                let artists = extract_artists artist_td in
                let is_various =
                  List.exists artists ~f:(fun a ->
                      String.equal (String.lowercase a) "various artists")
                in
                if String.is_empty title || List.is_empty artists || is_various then None
                else
                  Some
                    {
                      title;
                      artists;
                      wiki_page = extract_wiki_page album_td;
                      chart_year = year;
                    }
            | _ -> None)

let normalize_title s =
  String.tr s ~target:'_' ~replacement:' ' |> String.lowercase

let fetch_release_years_batch (pages : string list) : (string, int) Hashtbl.t =
  let results = Hashtbl.create (module String) in
  let redirects = Hashtbl.create (module String) in

  List.chunks_of pages ~length:50
  |> List.iteri ~f:(fun i chunk ->
         printf "[*] Fetching album release years batch %d (%d albums)...\n%!"
           (i + 1) (List.length chunk);
         let params =
           [
             ("action", [ "query" ]);
             ("prop", [ "revisions" ]);
             ("rvprop", [ "content" ]);
             ("rvslots", [ "main" ]);
             ("rvsection", [ "0" ]);
             ("redirects", [ "1" ]);
             ("format", [ "json" ]);
             ("formatversion", [ "2" ]);
             ("titles", [ String.concat chunk ~sep:"|" ]);
           ]
         in
         (match get_wiki_json params with
         | Error msg -> eprintf "  [!] Batch %d failed: %s\n%!" (i + 1) msg
         | Ok json ->
             let open Yojson.Basic.Util in
             let query = json |> member "query" in

             (match query |> member "redirects" with
             | `List redirs ->
                 List.iter redirs ~f:(fun r ->
                     let from_t = r |> member "from" |> to_string |> normalize_title in
                     let to_t = r |> member "to" |> to_string |> normalize_title in
                     Hashtbl.set redirects ~key:from_t ~data:to_t)
             | _ -> ());

             (match query |> member "pages" with
             | `List pages_json ->
                 List.iter pages_json ~f:(fun p ->
                     match p |> member "title" |> to_string_option with
                     | None -> ()
                     | Some title -> (
                         let content =
                           try
                             p |> member "revisions" |> index 0 |> member "slots"
                             |> member "main" |> member "content" |> to_string
                           with _ -> ""
                         in
                         match Re.exec_opt released_line_re content with
                         | None -> ()
                         | Some m ->
                             let line = Re.Group.get m 1 in
                             Re.exec_opt year_re line
                             |> Option.iter ~f:(fun ym ->
                                    let y = Re.Group.get ym 1 |> Int.of_string in
                                    Hashtbl.set results
                                      ~key:(normalize_title title) ~data:y)))
             | _ -> ()));
         Core_unix.sleep 2);

  Hashtbl.iteri redirects ~f:(fun ~key:from_t ~data:to_t ->
      Option.iter (Hashtbl.find results to_t) ~f:(fun y ->
          Hashtbl.set results ~key:from_t ~data:y));
  results

let dedup_key (e : chart_entry) =
  let artists_key =
    e.artists |> List.map ~f:String.lowercase |> String.concat ~sep:"|"
  in
  sprintf "%s::%s" (String.lowercase e.title) artists_key

let scrape_years ~start_year ~end_year =
  let seen = Hashtbl.create (module String) in
  let unique_entries = ref [] in

  for year = start_year to end_year do
    let page = chart_page_title year in
    printf "[*] Scraping chart year %d (%s)...\n%!" year page;
    (match fetch_wiki_html page with
    | Error msg -> eprintf "  [!] Error scraping %d: %s\n%!" year msg
    | Ok html ->
        let entries = parse_chart_year year html in
        List.iter entries ~f:(fun entry ->
            let key = dedup_key entry in
            if not (Hashtbl.mem seen key) then (
              Hashtbl.set seen ~key ~data:();
              unique_entries := entry :: !unique_entries)));
    Core_unix.sleep 2
  done;

  let entries = List.rev !unique_entries in
  let wiki_pages = List.filter_map entries ~f:(fun e -> e.wiki_page) in
  printf "[*] Found %d unique albums. Fetching release years in batches...\n%!"
    (List.length entries);

  let year_map = fetch_release_years_batch wiki_pages in
  List.map entries ~f:(fun entry ->
      let release_year =
        entry.wiki_page
        |> Option.bind ~f:(fun p -> Hashtbl.find year_map (normalize_title p))
        |> Option.value ~default:entry.chart_year
      in
      { title = entry.title; artists = entry.artists; release_year })

let check_rc rc =
  let open Sqlite3 in
  match rc with
  | Rc.OK | Rc.DONE -> ()
  | _ -> failwith (Rc.to_string rc)

let write_scraped_albums db (albums : scraped_album list) =
  let open Sqlite3 in
  check_rc (exec db "BEGIN TRANSACTION");

  let artist_ins_sql = "INSERT OR IGNORE INTO artist (name) VALUES (?)" in
  let artist_sel_sql = "SELECT id FROM artist WHERE name = ? COLLATE NOCASE LIMIT 1" in
  let album_exists_sql =
    "SELECT a.id FROM album a
     JOIN album_artist aa ON a.id = aa.album_id
     WHERE a.title = ? COLLATE NOCASE AND aa.artist_id = ?
     LIMIT 1"
  in
  let album_ins_sql =
    "INSERT INTO album (title, release_year, scrape_status) VALUES (?, ?, 0)"
  in
  let album_artist_sql =
    "INSERT OR IGNORE INTO album_artist (album_id, artist_id) VALUES (?, ?)"
  in

  let art_ins_stmt = prepare db artist_ins_sql in
  let art_sel_stmt = prepare db artist_sel_sql in
  let alb_chk_stmt = prepare db album_exists_sql in
  let alb_ins_stmt = prepare db album_ins_sql in
  let aa_stmt = prepare db album_artist_sql in

  try
    List.iter albums ~f:(fun alb ->
        let artist_ids =
          List.map alb.artists ~f:(fun name ->
              check_rc (bind art_ins_stmt 1 (Data.TEXT name));
              check_rc (step art_ins_stmt);
              check_rc (reset art_ins_stmt);

              check_rc (bind art_sel_stmt 1 (Data.TEXT name));
              let id =
                match step art_sel_stmt with
                | Rc.ROW ->
                    let id =
                      match column art_sel_stmt 0 with
                      | Data.INT i -> i
                      | _ -> failwith "Artist ID not an integer"
                    in
                    check_rc (reset art_sel_stmt);
                    id
                | rc -> failwith (Rc.to_string rc)
              in
              id)
        in

        let already_exists =
          match artist_ids with
          | [] -> false
          | primary_artist_id :: _ ->
              check_rc (bind alb_chk_stmt 1 (Data.TEXT alb.title));
              check_rc (bind alb_chk_stmt 2 (Data.INT primary_artist_id));
              let found =
                match step alb_chk_stmt with
                | Rc.ROW -> true
                | Rc.DONE -> false
                | rc -> failwith (Rc.to_string rc)
              in
              check_rc (reset alb_chk_stmt);
              found
        in

        if not already_exists then (
          check_rc (bind alb_ins_stmt 1 (Data.TEXT alb.title));
          check_rc (bind alb_ins_stmt 2 (Data.INT (Int64.of_int alb.release_year)));
          check_rc (step alb_ins_stmt);
          check_rc (reset alb_ins_stmt);

          let new_album_id = last_insert_rowid db in
          List.iter artist_ids ~f:(fun artist_id ->
              check_rc (bind aa_stmt 1 (Data.INT new_album_id));
              check_rc (bind aa_stmt 2 (Data.INT artist_id));
              check_rc (step aa_stmt);
              check_rc (reset aa_stmt))));

    check_rc (finalize art_ins_stmt);
    check_rc (finalize art_sel_stmt);
    check_rc (finalize alb_chk_stmt);
    check_rc (finalize alb_ins_stmt);
    check_rc (finalize aa_stmt);
    check_rc (exec db "COMMIT TRANSACTION")
  with e ->
    ignore (finalize art_ins_stmt);
    ignore (finalize art_sel_stmt);
    ignore (finalize alb_chk_stmt);
    ignore (finalize alb_ins_stmt);
    ignore (finalize aa_stmt);
    ignore (exec db "ROLLBACK TRANSACTION");
    raise e