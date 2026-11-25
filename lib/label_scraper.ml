open Core

type known_label_data = {
  id : int;
  mbid : string;
}

type ownership_edge = {
  parent_mbid : string;
  parent_name : string;
  start_year : int option;
  end_year : int option;
}

type label_data = {
  child_id : int;
  parents : ownership_edge list;
}

let uri_of_mbid mbid = Uri.make
  ~scheme:"https"
  ~host:"musicbrainz.org"
  ~path:(sprintf "/ws/2/label/%s" mbid)
  ~query:[("inc", [ "label-rels" ]); ("fmt", [ "json" ])]
  () |> Uri.to_string

let user_agent_header = 
  ("User-Agent", "Music-data-scraper (github.com/dante-ipp/country-music-data-project)")

let rec get_with_retry ?(attempts=3) url =
  let result = Ezcurl.get ~headers:[user_agent_header] ~url () in
  match result with 
  | Ok response -> 
      if response.code = 200 then Ok response.body 
      else if response.code = 503 && attempts > 1 then begin
        printf "  [~] MusicBrainz busy (503). Retrying in 5 seconds... (%d attempts left)\n%!" (attempts - 1);
        Core_unix.sleep 5;
        get_with_retry ~attempts:(attempts - 1) url
      end
      else Error (sprintf "HTTP Error: %d - %s" response.code response.body)
  | Error (_, error_msg) -> 
      if attempts > 1 then begin
        printf "  [~] Network error. Retrying in 5 seconds... (%d attempts left)\n%!" (attempts - 1);
        Core_unix.sleep 5;
        get_with_retry ~attempts:(attempts - 1) url
      end
      else Error (sprintf "Curl failed: %s" error_msg)

let parse_year_opt = function
| `String s when String.length s > 4 -> 
  Option.try_with (fun () -> Int.of_string (String.sub s ~pos:0 ~len:4))
| _ -> None


let parse_parent_relations json_str = 
  let json = Yojson.Basic.from_string json_str in
  let open Yojson.Basic.Util in json
  |> member "relations"
  |> to_list
  |> List.filter_map ~f:(fun rel -> 
    let rel_type = rel |> member "type" |> to_string in
    let direction = rel |> member "direction" |> to_string in
    let is_parent_rel = 
      String.equal direction "backward" 
      && (String.equal rel_type "label ownership"
      || String.equal rel_type "imprint") in
    if not is_parent_rel then None
    else let lbl = rel |> member "label" in
    Some
    { 
      parent_mbid = lbl |> member "id" |> to_string;
      parent_name = lbl |> member "name" |> to_string |> String.strip;
      start_year = parse_year_opt (rel |> member "begin");
      end_year = parse_year_opt (rel |> member "end")
    })

let safe_parse_relations json_str = 
  try Ok (parse_parent_relations json_str)
  with
  | Yojson.Json_error msg -> Error (sprintf "Malformed JSON: %s" msg)
  | Yojson.Basic.Util.Type_error (msg, _) -> Error (sprintf "Missing/Invalid album field: %s" msg)
  | _ -> Error "Unknown error parsing track data" 


let ( let* ) r f = Result.bind r ~f    

let get_label_data l =
  let url = uri_of_mbid l.mbid in
  let res = get_with_retry url in
  Core_unix.sleep 2;
  let* json_str = res in
  safe_parse_relations json_str

let check_rc rc =
  let open Sqlite3 in match rc with
  | Rc.OK | Rc.DONE -> ()
  | _ -> failwith (Rc.to_string rc)

let get_known_labels db ~status =
  let open Sqlite3 in 
  let sql = "
  SELECT l.id, l.mbid FROM label l
  WHERE l.scrape_status = ? AND l.mbid IS NOT NULL;
  " in 
  let stmt = prepare db sql in
  try 
    check_rc (bind stmt 1 (Data.INT (Int64.of_int status)));

    let rec helper acc = 
      match step stmt with 
      | Rc.ROW ->
        let id = match column stmt 0 with Data.INT i -> (Int.of_int64_exn i) | _ -> 0 in 
        let mbid = match column stmt 0 with Data.TEXT str -> str | _ -> "" in
        let label_data = { id; mbid; } in 
        helper (label_data :: acc)
      | Rc.DONE -> acc 
      | rc -> failwith (Rc.to_string rc)
    in let results = helper [] in
    check_rc (finalize stmt);
    List.rev results
  with e -> 
    ignore (finalize stmt); 
    raise e

let opt_int_to_data = function
  | Some y -> Sqlite3.Data.INT (Int64.of_int y)
  | None -> Sqlite3.Data.NULL

let insert_label_data db l = 
  let open Sqlite3 in
  check_rc (exec db "BEGIN TRANSACTION");

  let insert_label_sql = "INSERT OR IGNORE INTO label (name, mbid) VALUES (?,?);" in
  let get_id_sql = "SELECT l.id FROM label l WHERE mbid = ? OR name = ? LIMIT 1" in
  let insert_ownership_sql = 
    "INSERT OR IGNORE INTO label_ownership (child_label_id, parent_label_id, start_year, end_year) 
    VALUES (?,?,?,?);"
  in

  let lbl_ins_stmt = prepare db insert_label_sql in
  let lbl_sel_stmt = prepare db get_id_sql in
  let own_ins_stmt = prepare db insert_ownership_sql in

  try List.iter ~f:(fun edge -> 
    check_rc (bind lbl_ins_stmt 1 (Data.TEXT edge.parent_name));
    check_rc (bind lbl_ins_stmt 2 (Data.TEXT edge.parent_mbid));
    check_rc (step lbl_ins_stmt);
    check_rc (reset lbl_ins_stmt);

    check_rc (bind lbl_sel_stmt 1 (Data.TEXT edge.parent_mbid));
    check_rc (bind lbl_sel_stmt 2 (Data.TEXT edge.parent_name));

    let parent_id = match step lbl_sel_stmt with
    | Rc.ROW -> 
      let id = match column lbl_sel_stmt 0 with
        | Data.INT i -> i
        | _ -> failwith "Parent label ID not an integer"
      in check_rc (reset lbl_sel_stmt); id
    | rc -> failwith (Rc.to_string rc) 
    in let child_id = Int64.of_int l.child_id in
    if Int64.(parent_id <> child_id) then (
      check_rc (bind own_ins_stmt 1 (Data.INT child_id));
      check_rc (bind own_ins_stmt 2 (Data.INT parent_id));
      check_rc (bind own_ins_stmt 3 (opt_int_to_data edge.start_year));
      check_rc (bind own_ins_stmt 4 (opt_int_to_data edge.end_year));
      check_rc (step own_ins_stmt);
      check_rc (reset own_ins_stmt);
    )
    ) l.parents;

    check_rc (finalize lbl_ins_stmt);
    check_rc (finalize lbl_sel_stmt);
    check_rc (finalize own_ins_stmt);
    check_rc (exec db "COMMIT TRANSACTION");
  with e -> 
    ignore (finalize lbl_ins_stmt);
    ignore (finalize lbl_sel_stmt);
    ignore (finalize own_ins_stmt);
    ignore (exec db "ROLLBACK TRANSACTION");
    raise e

let set_label_scrape_status db ~label_id ~status =
  let open Sqlite3 in
  let sql = "UPDATE label SET scrape_status = ? WHERE id = ?" in
  let stmt = prepare db sql in
  
  try
    check_rc (bind stmt 1 (Data.INT (Int64.of_int status)));
    check_rc (bind stmt 2 (Data.INT (Int64.of_int label_id)));
    
    check_rc (step stmt);
    check_rc (finalize stmt)
  with e -> 
    ignore (finalize stmt);
    raise e