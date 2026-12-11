(* Song blocks: groups of consecutive scenes delimited by a scene whose name starts
   with a marker prefix (default ">>"), the same convention used by scripts/als_reorder.py.
   A session clip belongs to the block containing its scene (clip slot id = scene id). *)

let default_prefix = ">>"

type block = {
  label : string;     (* scene name with the prefix stripped, e.g. "VAGALUME" *)
  start_index : int;  (* 0-based index of the block's first scene *)
  scene_count : int;
}

type scene_info = {
  song : string option;  (* None = header scene, before the first block *)
  position : int;        (* 1-based position within the block (or header) *)
  total : int;           (* number of scenes in the block (or header) *)
  scene_name : string;   (* scene's own name; "" for block-marker scenes (label covers it) *)
}

module IntHashtbl = Hashtbl.Make (Int)

type t = {
  blocks : block list;
  by_scene_id : scene_info IntHashtbl.t;
}

let song_labels t = List.map (fun b -> b.label) t.blocks

let lookup t scene_id = IntHashtbl.find_opt t.by_scene_id scene_id

(** [detect ?prefix scenes] splits [scenes] into song blocks. Returns [None] when no
    scene name starts with [prefix], i.e. the set doesn't use the song notation. *)
let detect ?(prefix = default_prefix) (scenes : Liveset.Scene.t list) : t option =
  let scenes = Array.of_list scenes in
  let num_scenes = Array.length scenes in
  let is_marker (s : Liveset.Scene.t) = String.starts_with ~prefix (String.trim s.name) in
  let starts =
    Array.to_list scenes
    |> List.mapi (fun i s -> (i, s))
    |> List.filter (fun (_, s) -> is_marker s)
    |> List.map (fun (i, (s : Liveset.Scene.t)) ->
        let nm = String.trim s.name in
        let label =
          String.sub nm (String.length prefix) (String.length nm - String.length prefix)
          |> String.trim
        in
        (i, label))
  in
  match starts with
  | [] -> None
  | (first_start, _) :: _ ->
    let blocks =
      List.mapi (fun k (idx, label) ->
          let next_start =
            match List.nth_opt starts (k + 1) with
            | Some (next_idx, _) -> next_idx
            | None -> num_scenes
          in
          { label; start_index = idx; scene_count = next_start - idx })
        starts
    in
    let by_scene_id = IntHashtbl.create num_scenes in
    let info_of_index i =
      match List.find_opt (fun b -> i >= b.start_index && i < b.start_index + b.scene_count) blocks with
      | Some b ->
        { song = Some b.label;
          position = i - b.start_index + 1;
          total = b.scene_count;
          scene_name = (if is_marker scenes.(i) then "" else String.trim scenes.(i).name) }
      | None ->
        (* header: scenes before the first block *)
        { song = None;
          position = i + 1;
          total = first_start;
          scene_name = String.trim scenes.(i).name }
    in
    Array.iteri (fun i (s : Liveset.Scene.t) -> IntHashtbl.replace by_scene_id s.id (info_of_index i)) scenes;
    Some { blocks; by_scene_id }
