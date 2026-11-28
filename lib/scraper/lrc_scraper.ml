open Core

type song_data = {
  id : int;
  title : string;
  artists : string list;
  album_name : string;
  duration_ms : int;
}

type lyrics = {
  song_id : int;
  lyrics : string option;
}

let user_agent_header =
  ( "User-Agent",
    "CountryMusicScraper/1.0 (https://github.com/dante-ipp/country-music-data-project)" )

let parens_re = Re.Pcre.regexp {|\s*[\(\[][^\)\]]*[\)\]]|}
let multi_space_re = Re.Pcre.regexp {|\s+|}

let normalize_mb_text s =
  let replacements =
    [
      ("\xe2\x80\x99", "'");
      ("\xe2\x80\x98", "'");
      ("\xe2\x80\x9c", "\"");
      ("\xe2\x80\x9d", "\"");
      ("\xe2\x80\x90", "-");
      ("\xe2\x80\x91", "-");
      ("\xe2\x80\x93", "-");
      ("\xe2\x80\x94", "-");
      ("\xe2\x80\xa6", "...");
    ]
  in
  List.fold replacements ~init:s ~f:(fun acc (pattern, with_) ->
      String.substr_replace_all acc ~pattern ~with_)
  |> String.strip

let strip_parens s =
  s
  |> Re.replace_string parens_re ~by:""
  |> Re.replace_string multi_space_re ~by:" "
  |> String.strip

let rec get_with_retry ?(attempts = 3) url =
  match Ezcurl.get ~headers:[ user_agent_header ] ~url () with
  | Ok response when response.code = 200 -> Ok response.body
  | Ok response when (response.code = 503 || response.code = 429) && attempts > 1 ->
      printf "  [~] LRCLIB busy (%d). Retrying in 5s... (%d attempts left)\n%!"
        response.code (attempts - 1);
      Core_unix.sleep 5;
      get_with_retry ~attempts:(attempts - 1) url
  | Ok response ->
      Error (sprintf "HTTP Error: %d - %s" response.code response.body)
  | Error (_, error_msg) when attempts > 1 ->
      printf "  [~] Network error (%s). Retrying in 5s... (%d attempts left)\n%!"
        error_msg (attempts - 1);
      Core_unix.sleep 5;
      get_with_retry ~attempts:(attempts - 1) url
  | Error (_, error_msg) ->
      Error (sprintf "Curl failed: %s" error_msg)

let lrc_get_uri ~artist (s : song_data) =
  let base_query =
    [
      ("artist_name", [ normalize_mb_text artist ]);
      ("album_name", [ normalize_mb_text s.album_name ]);
      ("track_name", [ normalize_mb_text s.title ]);
    ]
  in
  let query =
    if s.duration_ms > 0 then
      ("duration", [ Int.to_string (s.duration_ms / 1000) ]) :: base_query
    else base_query
  in
  Uri.make ~scheme:"https" ~host:"lrclib.net" ~path:"/api/get" ~query ()
  |> Uri.to_string

let lrc_search_uri ~artist (s : song_data) =
  let query =
    [
      ("artist_name", [ normalize_mb_text artist ]);
      ("track_name", [ s.title |> normalize_mb_text |> strip_parens ]);
    ]
  in
  Uri.make ~scheme:"https" ~host:"lrclib.net" ~path:"/api/search" ~query ()
  |> Uri.to_string

let extract_lyrics_from_obj ~song_id json =
  let open Yojson.Basic.Util in
  let is_instrumental =
    json |> member "instrumental" |> to_bool_option |> Option.value ~default:false
  in
  if is_instrumental then Some { song_id; lyrics = None }
  else
    match json |> member "plainLyrics" |> to_string_option with
    | Some txt when not (String.is_empty (String.strip txt)) ->
        Some { song_id; lyrics = Some txt }
    | _ -> None

let safe_parse_get_json ~song_id json_str =
  try
    let json = Yojson.Basic.from_string json_str in
    match extract_lyrics_from_obj ~song_id json with
    | Some l -> Ok l
    | None -> Error "No plainLyrics in /api/get response"
  with
  | Yojson.Json_error msg -> Error (sprintf "Malformed JSON: %s" msg)
  | Yojson.Basic.Util.Type_error (msg, _) -> Error (sprintf "Invalid field: %s" msg)
  | e -> Error (sprintf "Unknown parse error: %s" (Exn.to_string e))

let safe_parse_search_json ~song_id json_str =
  try
    let open Yojson.Basic.Util in
    let results = Yojson.Basic.from_string json_str |> to_list in
    match List.find_map results ~f:(extract_lyrics_from_obj ~song_id) with
    | Some l -> Ok l
    | None -> Error "No usable lyrics in /api/search results"
  with
  | Yojson.Json_error msg -> Error (sprintf "Malformed JSON: %s" msg)
  | Yojson.Basic.Util.Type_error (msg, _) -> Error (sprintf "Invalid field: %s" msg)
  | e -> Error (sprintf "Unknown parse error: %s" (Exn.to_string e))

let fetch_for_single_artist ~artist (s : song_data) =
  let get_url = lrc_get_uri ~artist s in
  let stage1 =
    match get_with_retry get_url with
    | Ok body -> safe_parse_get_json ~song_id:s.id body
    | Error e -> Error e
  in
  Core_unix.sleep 1;
  match stage1 with
  | Ok res -> Ok res
  | Error _ ->
      let search_url = lrc_search_uri ~artist s in
      let stage2 =
        match get_with_retry search_url with
        | Ok body -> safe_parse_search_json ~song_id:s.id body
        | Error e -> Error e
      in
      Core_unix.sleep 1;
      stage2

let rec fetch_for_artist ~artists (s : song_data) =
  match artists with
  | [] -> Error "No artist matched on LRCLIB"
  | curr_artist :: others -> (
      match fetch_for_single_artist ~artist:curr_artist s with
      | Ok res -> Ok res
      | Error _ -> fetch_for_artist ~artists:others s)

let fetch_lyrics s =
  fetch_for_artist ~artists:s.artists s
let check_rc rc =
  let open Sqlite3 in match rc with
  | Rc.OK | Rc.DONE -> ()
  | _ -> failwith (Rc.to_string rc)

let song_data_from_db db ~status=
  let open Sqlite3 in
  let sql = "
  SELECT s.id, s.title, GROUP_CONCAT(ar.name, '|'), a.title, s.duration_ms
  FROM song s
  LEFT JOIN album a ON a.id = s.album_id
  LEFT JOIN song_artist sa ON s.id = sa.song_id
  LEFT JOIN artist ar ON sa.artist_id = ar.id
  WHERE s.scrape_status = ?
  GROUP BY s.id" in
  let stmt = prepare db sql in
  check_rc (bind stmt 1 (Data.INT (Int64.of_int status)));
  let rec helper acc = 
    match step stmt with
    | Rc.ROW -> 
      let id = match column stmt 0 with 
      | Data.INT i -> Int64.to_int_exn i | _ -> 0 in

      let title = match column stmt 1 with 
      | Data.TEXT str -> str | _ -> "" in 

      let artists = match column stmt 2 with 
      | Data.TEXT str -> str |> String.split ~on:'|' 
      | _ -> [] in

      let album_name = match column stmt 3 with 
      | Data.TEXT str -> str | _ -> "" in

      let duration_ms = match column stmt 4 with 
      | Data.INT i -> Int64.to_int_exn i | _ -> 0 in
      helper ({id; title; artists; album_name; duration_ms} :: acc) 
    | Rc.DONE -> acc
    | _ -> failwith "database error during read"
  in (try let results = helper [] in
    ignore (finalize stmt); 
    List.rev results
  with e -> 
    ignore (finalize stmt);
    raise e)

let write_lyrics db l =
  let open Sqlite3 in
  check_rc (exec db "BEGIN TRANSACTION");

  let sql = "UPDATE song SET lyrics = ? WHERE id = ?" in
  let stmt = prepare db sql in

  try 
    let song_id = Int64.of_int l.song_id in
    let lyrics = match l.lyrics with 
    | Some l -> Data.TEXT l
    | None -> Data.NULL
    in

    check_rc (bind stmt 1 lyrics);
    check_rc (bind stmt 2 (Data.INT song_id));

    check_rc (step stmt);
    check_rc (finalize stmt);
    check_rc (exec db "COMMIT TRANSACTION");

with e -> 
  ignore (exec db "ROLLBACK TRANSACTION");
  ignore (finalize stmt);
  raise e

let set_lyric_scrape_status db ~song_id ~status =
  let open Sqlite3 in
  let sql = "UPDATE song SET scrape_status = ? WHERE id = ?" in
  let stmt = prepare db sql in

  try 
    check_rc (bind stmt 1 (Data.INT (Int64.of_int status)));
    check_rc (bind stmt 2 (Data.INT (Int64.of_int song_id)));

    check_rc (step stmt);
    check_rc (finalize stmt);
  with e -> 
    ignore (finalize stmt);
    raise e

