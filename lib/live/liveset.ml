open Alsdiff_base
open Alsdiff_base.Diff


module Locator = struct
  type t = {
    id : int; [@id.id] [@patch.skip] [@view.const]
    name : string;
    time : float; [@view.scalar time]
  } [@@deriving eq, id, patch, view_spec] [@@patch.generate_diff]

  let create (xml : Xml.t) (_file_path : string) : t =
    match xml with
    | Xml.Element { name = "Locator"; _ } ->
      let id = Xml.get_int_attr "Id" xml in
      let name = Upath.get_attr "/Name" "Value" xml in
      let time = Upath.get_float_attr "/Time" "Value" xml in
      { id; name; time }
    | _ -> raise (Xml.Xml_error (xml, "Invalid XML element for creating Locator"))
end

module Scene = struct
  (* Scenes are presentation context for session-view clips (the ClipSlot id of a session
     clip equals its Scene id), not diffed content — so no PPX derives here. List order
     follows the XML, which is the scene order in Live. *)
  type t = {
    id : int;
    name : string;
  }

  let create (xml : Xml.t) : t =
    match xml with
    | Xml.Element { name = "Scene"; _ } ->
      let id = Xml.get_int_attr "Id" xml in
      let name = Upath.get_attr_opt "/Name" "Value" xml |> Option.value ~default:"" in
      { id; name }
    | _ -> raise (Xml.Xml_error (xml, "Invalid XML element for creating Scene"))
end

module Version = struct
  type t = {
    major : string;
    minor : string;
    revision : string;
  } [@@deriving eq, patch, view_spec] [@@patch.generate_diff]
end


module IntHashtbl = Hashtbl.Make(Int)


type pointee =
  | DevicePointee of Device.t
  | DeviceParamPointee of Device.DeviceParam.t   (* TODO: make those param pointees a tuple like (Device.t, Device.DeviceParam.t) *)
  | Max4LiveParamPointee of Device.Max4LiveParam.t
  | PluginParamPointee of Device.PluginParam.t
  | MacroPointee of Device.Macro.t
  | TrackParamPointee of string * string  (* (track_name, param_name) *)


type t = {
  name : string;
  version : Version.t;
  creator : string;
  tracks : Track.t list;        (* for Audio, MIDI and Group tracks *)
  returns : Track.t list;       (* only Return tracks *)
  main : Track.t;
  locators : Locator.t list;
  scenes : Scene.t list;
  pointees : pointee IntHashtbl.t;
}

(* Helper to extract devices from any track type *)
let get_track_devices = function
  | Track.Midi t -> t.devices
  | Track.Audio t | Track.Group t | Track.Return t -> t.devices
  | Track.Main t -> t.devices

(* Recursive helper to process a device and its children (for Groups) *)
let rec process_device_recursive (pointees : pointee IntHashtbl.t) (device : Device.t) : unit =
  (* 1. Add the device itself to the pointees table *)
  let pointee_id = match device with
    | Device.Regular reg -> reg.pointee
    | Device.Plugin plugin -> plugin.pointee
    | Device.Max4Live m4l -> m4l.pointee
    | Device.Group group -> group.pointee
  in
  IntHashtbl.add pointees pointee_id (DevicePointee device);

  (* 2. Process parameters based on device type *)
  match device with
  | Device.Regular reg ->
    List.iter (fun (param : Device.DeviceParam.t) ->
        IntHashtbl.add pointees param.base.automation (DeviceParamPointee param);
        IntHashtbl.add pointees param.base.modulation (DeviceParamPointee param)
      ) reg.params

  | Device.Plugin plugin ->
    List.iter (fun (param : Device.PluginParam.t) ->
        IntHashtbl.add pointees param.base.automation (PluginParamPointee param);
        IntHashtbl.add pointees param.base.modulation (PluginParamPointee param)
      ) plugin.params

  | Device.Max4Live m4l ->
    List.iter (fun (param : Device.Max4LiveParam.t) ->
        IntHashtbl.add pointees param.base.automation (Max4LiveParamPointee param);
        IntHashtbl.add pointees param.base.modulation (Max4LiveParamPointee param)
      ) m4l.params

  | Device.Group group ->
    (* Process Macros *)
    List.iter (fun (macro : Device.Macro.t) ->
        IntHashtbl.add pointees macro.base.automation (MacroPointee macro);
        IntHashtbl.add pointees macro.base.modulation (MacroPointee macro)
      ) group.macros;

    (* Process Branches Recursively *)
    process_group_branches pointees group.branches

(* Helper to traverse Device.Group branches *)
and process_group_branches (pointees : pointee IntHashtbl.t) (branches : Device.branch list) : unit =
  List.iter (fun (branch : Device.branch) ->
      (* A. Recursively process devices in this branch *)
      List.iter (process_device_recursive pointees) branch.devices;

      (* B. Process Branch Mixer Parameters *)
      (* Branch mixer has: volume, pan, speaker, on *)
      let mixer = branch.mixer in
      let mixer_params =
        let opts = [mixer.volume; mixer.pan] |> List.filter_map Fun.id in
        mixer.speaker :: mixer.on :: opts
      in
      List.iter (fun (param : Device.DeviceParam.t) ->
          IntHashtbl.add pointees param.base.automation (DeviceParamPointee param);
          IntHashtbl.add pointees param.base.modulation (DeviceParamPointee param)
        ) mixer_params
    ) branches

and process_mixer_automation (pointees : pointee IntHashtbl.t)
    (mixer : Track.Mixer.t) (track_name : string) : unit =
  let mixer_params = [
    (mixer.Track.Mixer.volume.automation, "Volume");
    (mixer.Track.Mixer.pan.automation, "Pan");
    (mixer.Track.Mixer.mute.automation, "Mute");
    (mixer.Track.Mixer.solo.automation, "Solo");
    (mixer.Track.Mixer.volume.modulation, "Volume Modulation");
    (mixer.Track.Mixer.pan.modulation, "Pan Modulation");
    (mixer.Track.Mixer.mute.modulation, "Mute Modulation");
    (mixer.Track.Mixer.solo.modulation, "Solo Modulation");
  ] in
  List.iter (fun (param_id, param_name) ->
      IntHashtbl.add pointees param_id (TrackParamPointee (track_name, param_name))
    ) mixer_params;
  List.iter (fun send ->
      IntHashtbl.add pointees send.Track.Send.amount.automation
        (TrackParamPointee (track_name, "Send to " ^ send.Track.Send.amount.name));
      IntHashtbl.add pointees send.Track.Send.amount.modulation
        (TrackParamPointee (track_name, "Send to " ^ send.Track.Send.amount.name ^ " Modulation"))
    ) mixer.Track.Mixer.sends

let build_pointees_table (liveset : t) : unit =
  (* Clear the existing hashtable *)
  IntHashtbl.clear liveset.pointees;

  (* Process each track *)
  List.iter (fun track ->
      let devices = get_track_devices track in
      (* Use the recursive function instead of the flat one *)
      List.iter (process_device_recursive liveset.pointees) devices;

      (* Process track mixer parameters *)
      let track_name = match track with
        | Track.Midi t -> t.Track.MidiTrack.name
        | Track.Audio t -> t.Track.AudioTrack.name
        | Track.Group t -> t.Track.AudioTrack.name
        | Track.Return t -> t.Track.AudioTrack.name
        | Track.Main t -> t.Track.MainTrack.name
      in

      (* Add track mixer automation IDs to pointees *)
      (match track with
       | Track.Midi t ->
         process_mixer_automation liveset.pointees t.Track.MidiTrack.mixer track_name
       | Track.Audio t ->
         process_mixer_automation liveset.pointees t.Track.AudioTrack.mixer track_name
       | Track.Group t ->
         process_mixer_automation liveset.pointees t.Track.AudioTrack.mixer track_name
       | Track.Return t ->
         process_mixer_automation liveset.pointees t.Track.AudioTrack.mixer track_name
       | Track.Main t ->
         let mixer = t.Track.MainTrack.mixer in
         let mixer_base = mixer.Track.MainMixer.base in
         (* Process base mixer parameters *)
         process_mixer_automation liveset.pointees mixer_base track_name;
         (* Process MainMixer-specific parameters *)
         let main_mixer_params = [
           (mixer.Track.MainMixer.tempo.automation, "Tempo");
           (mixer.Track.MainMixer.time_signature.automation, "Time Signature");
           (mixer.Track.MainMixer.crossfade.automation, "Crossfade");
           (mixer.Track.MainMixer.global_groove.automation, "Global Groove");
           (mixer.Track.MainMixer.tempo.modulation, "Tempo Modulation");
           (mixer.Track.MainMixer.time_signature.modulation, "Time Signature Modulation");
           (mixer.Track.MainMixer.crossfade.modulation, "Crossfade Modulation");
           (mixer.Track.MainMixer.global_groove.modulation, "Global Groove Modulation");
         ] in
         List.iter (fun (param_id, param_name) ->
             IntHashtbl.add liveset.pointees param_id (TrackParamPointee (track_name, param_name))
           ) main_mixer_params
      )
    ) (liveset.main :: liveset.tracks @ liveset.returns)


let create (xml : Xml.t) (file_path : string) : t =
  (* 1. Validate XML structure *)
  (match xml with
   | Xml.Element { name = "Ableton"; _ } ->
     (* Check for LiveSet child *)
     (match Upath.find_opt "LiveSet" xml with
      | Some _ -> ()
      | None -> raise (Xml.Xml_error (xml, "Invalid Ableton file: missing LiveSet element")))
   | Xml.Element { name; _ } ->
     raise (Xml.Xml_error (xml, "Invalid Ableton file: expected root element 'Ableton', got '" ^ name ^ "'"))
   | _ ->
     raise (Xml.Xml_error (xml, "Invalid Ableton file: root is not an element"))
  );

  (* 2. Extract version information *)
  let version =
    try
      let major = Xml.get_attr "MajorVersion" xml in
      let minor = Xml.get_attr "MinorVersion" xml in
      let revision = Xml.get_attr_opt "Revision" xml |> Option.value ~default:"" in
      { Version.major; minor; revision }
    with Not_found ->
      (* Handle edge case where version info might be structured differently *)
      { Version.major = "Unknown"; minor = "Unknown"; revision = "Unknown" }
  in

  (* 3. Extract creator information *)
  let creator = Xml.get_attr_opt "Creator" xml |> Option.value ~default:"Unknown" in

  (* 4. Extract name from file path *)
  let name =
    file_path
    |> Filename.basename
    |> Filename.remove_extension
  in

  (* 5. Find LiveSet element *)
  let liveset_xml = Upath.find "LiveSet" xml |> snd in

  (* 6. Parse tracks *)
  let tracks_xml = Upath.find "Tracks" liveset_xml |> snd in

  let tracks =
    Xml.get_childs tracks_xml
    |> List.filter_map (fun track_xml ->
        match Xml.get_name track_xml with
        | "MidiTrack" | "AudioTrack" | "GroupTrack" -> Some (Track.create track_xml)
        | _ -> None
      )
  in

  let returns =
    Xml.get_childs tracks_xml
    |> List.filter_map (fun track_xml ->
        match Xml.get_name track_xml with
        | "ReturnTrack" -> Some (Track.create track_xml)
        | _ -> None
      )
  in

  let main =
    Upath.find "/'(Main|Master)Track'" liveset_xml |> snd |> Track.create
  in

  (* 7. Parse locators *)
  let locators =
    try
      let locators_xml = Upath.find "/Locators/Locators" liveset_xml |> snd in
      Xml.get_childs locators_xml
      |> List.filter_map (function
          | Xml.Element { name = "Locator"; _ } as locator_xml ->
            Some (Locator.create locator_xml file_path)
          | _ -> None
        )
    with Upath.Path_not_found (_, _) -> []
  in

  (* 8. Parse scenes (session view rows; context for grouping session clips) *)
  let scenes =
    try
      let scenes_xml = Upath.find "Scenes" liveset_xml |> snd in
      Xml.get_childs scenes_xml
      |> List.filter_map (function
          | Xml.Element { name = "Scene"; _ } as scene_xml -> Some (Scene.create scene_xml)
          | _ -> None)
    with Upath.Path_not_found (_, _) -> []
  in

  (* 9. Create initial liveset record *)
  let liveset = {
    name;
    version;
    creator;
    tracks;
    returns;
    main;
    locators;
    scenes;
    pointees = IntHashtbl.create 512  (* Initial size estimate *)
  } in

  (* 10. Build pointees table *)
  build_pointees_table liveset;

  (* 11. Return the fully initialized liveset *)
  liveset

module Patch = struct
  type t = {
    name : string atomic_update;
    version : Version.Patch.t structured_update;
    creator : string atomic_update;
    main : Track.MainTrack.Patch.t structured_update;
    tracks : (Track.t, Track.Patch.t) structured_change list;
    returns : (Track.t, Track.Patch.t) structured_change list;
    locators : (Locator.t, Locator.Patch.t) structured_change list;
    (* Pointees tables for name resolution in all change types *)
    old_pointees : pointee IntHashtbl.t;
    new_pointees : pointee IntHashtbl.t;
    (* Scene lists from both sides, for session-clip grouping by song block.
       Like pointees: display metadata, not diffed content. *)
    old_scenes : Scene.t list;
    new_scenes : Scene.t list;
  }

  let is_empty p =
    is_unchanged_atomic_update p.name &&
    is_unchanged_update (module Version.Patch) p.version &&
    is_unchanged_atomic_update p.creator &&
    is_unchanged_update (module Track.MainTrack.Patch) p.main &&
    List.for_all (is_unchanged_change (module Track.Patch)) p.tracks &&
    List.for_all (is_unchanged_change (module Track.Patch)) p.returns &&
    List.for_all (is_unchanged_change (module Locator.Patch)) p.locators
    (* Note: pointees tables are metadata for display, not diffed content *)
end

let diff (old_liveset : t) (new_liveset : t) : Patch.t =
  let name_change = diff_atomic_value (module String) old_liveset.name new_liveset.name in
  let version_change = diff_complex_value (module Version) old_liveset.version new_liveset.version in
  let creator_change = diff_atomic_value (module String) old_liveset.creator new_liveset.creator in
  let main_change =
    match old_liveset.main, new_liveset.main with
    | Track.Main old_main, Track.Main new_main ->
      diff_complex_value_id (module Track.MainTrack) old_main new_main
    | _ -> failwith "Liveset.main must always contain Track.Main"
  in
  let tracks_changes =
    diff_list_id (module Track) old_liveset.tracks new_liveset.tracks
    |> filter_changes (module Track.Patch)
  in
  let returns_changes =
    diff_list_id (module Track) old_liveset.returns new_liveset.returns
    |> filter_changes (module Track.Patch)
  in
  let locators_changes =
    diff_list_id (module Locator) old_liveset.locators new_liveset.locators
    |> filter_changes (module Locator.Patch)
  in

  {
    Patch.name = name_change;
    version = version_change;
    creator = creator_change;
    main = main_change;
    tracks = tracks_changes;
    returns = returns_changes;
    locators = locators_changes;
    old_pointees = IntHashtbl.copy old_liveset.pointees;
    new_pointees = IntHashtbl.copy new_liveset.pointees;
    old_scenes = old_liveset.scenes;
    new_scenes = new_liveset.scenes;
  }

let find_track name liveset =
  match name with
  | "Main" -> Some liveset.main
  | _ ->
    let re = Re.Pcre.re name |> Re.compile in
    let rec find = function
      | [] -> None
      | x :: _ when Re.execp re (Track.get_name x) -> Some x
      | _ :: xs -> find xs
    in
    let ( <|> ) op1 op2 =
      match op1 with
      | Some _ -> op1
      | None -> op2
    in
    find liveset.tracks <|> find liveset.returns

(** [get_pointee_name_from_table_opt] resolves a pointee ID to a human-readable name,
    returning None if not found. *)
let get_pointee_name_from_table_opt (pointees : pointee IntHashtbl.t) (pointee_id : int) : string option =
  match IntHashtbl.find_opt pointees pointee_id with
  | None -> None
  | Some pointee ->
    Some (match pointee with
        | DevicePointee device ->
          let device_name = match device with
            | Device.Regular d -> d.Device.device_name
            | Device.Plugin d -> d.Device.device_name
            | Device.Max4Live d -> d.Device.device_name
            | Device.Group d -> d.Device.device_name
          in
          Printf.sprintf "Device: %s" device_name
        | DeviceParamPointee param ->
          Printf.sprintf "Parameter: %s" param.Device.DeviceParam.base.name
        | PluginParamPointee param ->
          Printf.sprintf "Plugin Parameter: %s" param.Device.PluginParam.base.name
        | Max4LiveParamPointee param ->
          Printf.sprintf "M4L Parameter: %s" param.Device.Max4LiveParam.base.name
        | MacroPointee macro ->
          Printf.sprintf "Macro: %s" macro.Device.Macro.base.name
        | TrackParamPointee (track_name, param_name) ->
          Printf.sprintf "%s: %s" track_name param_name)

(** [get_pointee_name_from_table] resolves a pointee ID to a human-readable name
    using a pointees table directly. *)
let get_pointee_name_from_table (pointees : pointee IntHashtbl.t) (pointee_id : int) : string =
  match get_pointee_name_from_table_opt pointees pointee_id with
  | Some name -> name
  | None -> Printf.sprintf "<Unknown Pointee %d>" pointee_id

(** [get_pointee_name] resolves a pointee ID to a human-readable name. *)
let get_pointee_name (pointee_id : int) (liveset : t) : string =
  get_pointee_name_from_table liveset.pointees pointee_id
