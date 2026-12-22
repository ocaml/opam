(**************************************************************************)
(*                                                                        *)
(*    Copyright 2012-2019 OCamlPro                                        *)
(*    Copyright 2012 INRIA                                                *)
(*                                                                        *)
(*  All rights reserved. This file is distributed under the terms of the  *)
(*  GNU Lesser General Public License version 2.1, with the special       *)
(*  exception on linking described in the file LICENSE.                   *)
(*                                                                        *)
(**************************************************************************)

let log fmt = OpamConsole.log "PACKAGE" fmt
let slog = OpamConsole.slog

module Version = struct

  type version = string

  type t = version

  let to_string x = x

  let of_string x =
    if String.length x = 0 then failwith "Package version can't be empty";
    String.iter (function
        | 'a'..'z' | 'A'..'Z' | '0'..'9' | '-' | '_' | '+' | '.' | '~' -> ()
        | c ->
          failwith
            (Printf.sprintf "Invalid character '%s' in package version %S"
               (Char.escaped c) x))
      x;
    x

  let default = "dev"

  let compare = OpamVersionCompare.compare

  let equal v1 v2 =
    compare v1 v2 = 0

  let to_json x =
    `String (to_string x)
  let of_json = function
    | `String x -> (try Some (of_string x) with _ -> None)
    | _ -> None

  module O = struct
    type t = version
    let to_string = to_string
    let compare = compare
    let to_json = to_json
    let of_json = of_json
  end

  module Set = OpamStd.Set.Make(O)

  module Map = OpamStd.Map.Make(O)

end

module Name = struct

  type t = string

  let to_string x = x

  let of_string x =
    if
      OpamCompat.String.fold_left (fun acc c ->
          match c with
          | 'a'..'z' | 'A'..'Z' -> false
          | '0'..'9' | '-' | '_' | '+' -> acc
          | c ->
            failwith
              (Printf.sprintf "Invalid character '%s' in package name %S"
                 (Char.escaped c) x))
        true x
    then
      failwith
        (Printf.sprintf "Package name %S should contain at least one letter" x);
    x

  let compare = OpamStd.String.compare_case

  let equal n1 n2 =
    compare n1 n2 = 0

  let to_json x = `String x
  let of_json = function
    | `String s -> (try Some (of_string s) with _ -> None)
    | _ -> None

  module O = struct
    type t = string
    let to_string = to_string
    let compare = compare
    let to_json = to_json
    let of_json = of_json
  end

  module Set = OpamStd.Set.Make(O)

  module Map = OpamStd.Map.Make(O)

end

type t = {
  name   : Name.t;
  version: Version.t;
}

let create name version = { name; version }

let name_to_string t = Name.to_string t.name
let version_to_string t = Version.to_string t.version

let name t = t.name

let version t = t.version

let sep = '.'

let of_string_opt s =
  if String.contains s ' ' ||
     String.contains s '\n' then
    None
  else match OpamStd.String.cut_at s sep with
    | None        -> None
    | Some (n, v) ->
      try Some { name = Name.of_string n; version = Version.of_string v }
      with Failure _ -> None

let of_string s = match of_string_opt s with
  | Some x -> x
  | None   -> failwith "OpamPackage.of_string"

let to_string t =
  match Version.to_string t.version with
  | "" -> Name.to_string t.name
  | _ -> Printf.sprintf "%s%c%s" (Name.to_string t.name) sep (Version.to_string t.version)

let compare nv1 nv2 =
  match Name.compare nv1.name nv2.name with
  | 0 -> Version.compare nv1.version nv2.version
  | i -> i

let hash nv = Hashtbl.hash nv

let equal nv1 nv2 =
  compare nv1 nv2 = 0

let to_json nv =
  `O [ ("name", Name.to_json (name nv));
       ("version", Version.to_json (version nv));
     ]
let of_json = function
  | `O dict ->
    (try
       let open OpamStd.Option.Op in
       Name.of_json (OpamStd.List.assoc String.equal "name" dict)
       >>= fun name ->
       Version.of_json (OpamStd.List.assoc String.equal "version" dict)
       >>= fun version -> Some {name; version}
     with Not_found -> None)
  | _ -> None

module O = struct
  type tmp = t
  type t = tmp
  let compare p1 p2 =
    let r = Name.compare p1.name p2.name in
    if r = 0 then Version.compare p1.version p2.version else r
  let hash = hash
  let equal = equal
  let to_string = to_string
  let to_json = to_json
  let of_json = of_json
end

module Set = OpamStd.Set.Make (O)

module Map = OpamStd.Map.Make (O)

let to_map nv =
  Set.fold (fun nv map ->
      let name = name nv in
      let version = version nv in
      try Name.Map.add name
            (Version.Set.add version (Name.Map.find name map)) map
      with Not_found -> Name.Map.add name (Version.Set.singleton version) map
    ) nv Name.Map.empty

let of_map nvm =
  Name.Map.fold (fun n -> Version.Set.fold (fun v -> Set.add (create n v)))
    nvm Set.empty

let keys map =
  Map.fold (fun nv _ set -> Set.add nv set) map Set.empty

(* $DIR/$NAME.$VERSION/ *)
let of_dirname f =
  f
  |> OpamFilename.basename_dir
  |> OpamFilename.Base.to_string
  |> of_string_opt

(* $DIR/$NAME.$VERSION/opam *)
let of_filename f =
  if OpamFilename.Base.equal
      (OpamFilename.basename f)
      (OpamFilename.Base.of_string OpamPathName.opam_f) then
    of_dirname (OpamFilename.dirname f)
  else if OpamFilename.check_suffix f OpamPathName.opam_suffix then
    of_string_opt OpamFilename.(Base.to_string (basename (chop_extension f)))
  else
    None

(* $NAME.$VERSION+opam.tar.gz *)
let of_archive f =
  let base = OpamFilename.basename f in
  match OpamStd.String.cut_at (OpamFilename.Base.to_string base) '+' with
  | None       -> None
  | Some (s,_) -> of_string_opt s

let list dir =
  log "list %a" (slog OpamFilename.Dir.to_string) dir;
  if OpamFilename.exists_dir dir then (
    let files = OpamFilename.rec_files dir in
    List.fold_left (fun set f ->
        match of_filename f with
        | None   -> set
        | Some p ->
          if not (Set.mem p set) then Set.add p set
          else
            let suffix = Filename.concat (to_string p) OpamPathName.opam_f in
            let files = List.filter (OpamFilename.ends_with suffix) files in
            OpamConsole.error_and_exit `File_error
              "Multiple definition of package %s in %s:\n%s"
              (to_string p) (OpamFilename.Dir.to_string dir)
              (OpamStd.Format.itemize ~bullet:"" OpamFilename.to_string files);
      ) Set.empty files
  ) else
    Set.empty

let prefixes repodir =
  log "prefixes %a" (slog OpamFilename.Dir.to_string) repodir;
  if OpamFilename.exists_dir repodir then (
    let files = OpamFilename.rec_files repodir in
    List.fold_left (fun map f ->
        match of_filename f with
        | None   -> map
        | Some p ->
          let pkgdir = OpamFilename.dirname_dir (OpamFilename.dirname f) in
          let prefix =
            match OpamFilename.remove_prefix_dir repodir pkgdir with
            | "" -> None
            | p  -> Some p
          in
          Map.add p prefix map
      ) Map.empty files
  ) else
    Map.empty

let versions_of_packages nvset =
  Set.fold
    (fun nv vset -> Version.Set.add (version nv) vset)
    nvset
    Version.Set.empty

let first_of_name set name =
  (* [Set.find_first] takes a monotonously increasing (over the
     package ordering) predicate and returns the first (i.e. lowest) element
     of the set that satisfies it in O(log(n)). If [find_first] is given a
     predicate that's not monotonously increasing, it will return nonsense,
     hence why it is not passed [(fun nv -> Name.equal nv.name name)]. *)
  match Set.find_first (fun nv -> Name.compare nv.name name >= 0) set with
  | nv when Name.equal nv.name name -> nv
  | _ -> raise Not_found

let has_name nvset n =
  match first_of_name nvset n with
  | _nv -> true
  | exception Not_found -> false

let names_of_packages nvset =
  Set.fold
    (fun nv vset -> Name.Set.add (name nv) vset)
    nvset
    Name.Set.empty

let package_of_name_aux empty split filter nv n =
  if n = "" then empty else
  let inf = {name = String.sub n 0 (String.length n - 1); version= ""} in
  let sup = {name = n^"\000"; version = ""} in
  let _, _, nv = split inf nv in
  let nv, _, _ = split sup nv in
  filter nv

let packages_of_name nv n =
  package_of_name_aux Set.empty Set.split
    (Set.filter (fun nv -> nv.name = n))
    nv n

let packages_of_name_map nv n =
  package_of_name_aux Map.empty Map.split
    (Map.filter (fun nv _ -> nv.name = n))
    nv n

let package_of_name nvset n =
  first_of_name nvset n

let package_of_name_opt nvset n =
  try Some (first_of_name nvset n) with Not_found -> None

let packages_of_names nvset nameset =
  Name.Set.fold
    (fun name acc ->
       Set.union acc (packages_of_name nvset name))
    nameset Set.empty

let versions_of_name packages n =
  versions_of_packages
    (packages_of_name packages n)

let filter_name_out packages name =
  Set.diff packages (packages_of_name packages name)

let max_version set name =
  let versions = versions_of_name set name in
  let version = Version.Set.max_elt versions in
  create name version

module Graph = (OpamParallel.MakeGraph (O) : OpamParallel.GRAPH with type V.t = t)

module Uniset = struct

  exception Multiple_versions of Name.t

  let multiple_versions n = raise (Multiple_versions n)

  type package = t

  (** We use a [package Name.Map.t] rather than a [version Name.Map.t] here
      because packages are what we use most of the time and this saves us from
      allocating a package everytime we look up or traverse a uniset. *)
  type t = Set.t

  let empty = Set.empty
  let is_empty = Set.is_empty
  let is_singleton = Set.is_singleton
  let choose = Set.choose
  let mem = Set.mem
  let compare = Set.compare

  let find name t = package_of_name t name
  let find_opt name t = package_of_name_opt t name

  let has_name n t = has_name t n

  let add nv t =
    match find nv.name t with
    | nv' when Version.equal nv.version nv'.version -> t
    | nv' -> Set.add nv (Set.remove nv' t)
    | exception Not_found -> Set.add nv t

  let resolve_conflict ~conflict ~old ~new_ t =
    match conflict old.name old.version new_.version with
    | None -> Set.remove old t
    | Some v when Version.equal v old.version -> t
    | Some version -> Set.add {old with version} (Set.remove old t)

  let add_w_conflict ~conflict new_ t =
    match find new_.name t with
    | old when Version.equal new_.version old.version -> t
    | old -> resolve_conflict ~conflict ~old ~new_ t
    | exception Not_found -> Set.add new_ t

  let find_set name_set t =
    Name.Set.fold
      (fun name acc ->
         match find_opt name t with
         | None -> acc
         | Some nv -> add nv acc)
      name_set
      empty

  let remove = Set.remove

  let remove_name n t =
    match find n t with
    | nv -> remove nv t
    | exception Not_found -> t

  let elements = Set.elements
  let fold = Set.fold
  let iter = Set.iter
  let filter = Set.filter
  let exists = Set.exists
  let partition = Set.partition

  let map ?(conflict= fun n _ _ -> multiple_versions n) f t =
    fold (fun nv acc -> add_w_conflict ~conflict (f nv) acc) t empty

  let union ?(conflict= fun _n _ v2 -> Some v2) t1 t2 =
    (* Adds elements of t2 into t1 *)
    fold (fun nv acc -> add_w_conflict ~conflict nv acc) t2 t1

  let inter = Set.inter
  let diff = Set.diff
  let union_set = Set.union
  let set_inter = Set.inter
  let set_diff t set = Set.diff t set
  let diff_set set t = Set.diff set t

  (* Call [conflict] when there is already a package with the same name.
     Does not check that the versions differ before calling [conflict].
     Only use this when folding over data structure that ensure unicity
     of name + version, such sets or map keys. *)
  let add_w_conflict_no_cmp ~conflict new_ t =
    match find new_.name t with
    | old -> resolve_conflict ~conflict ~old ~new_ t
    | exception Not_found -> Set.add new_ t

  let of_set ?(conflict=fun n _ _ -> multiple_versions n) set =
    Set.fold (add_w_conflict_no_cmp ~conflict) set empty

  let to_set t = t

  let of_map ?(conflict=fun n _ _ -> multiple_versions n) map =
    Map.fold (fun nv _val acc -> add_w_conflict_no_cmp ~conflict nv acc) map empty

  let of_list ?(conflict=fun n _ _ -> multiple_versions n) l =
    List.fold_left (fun acc nv -> add_w_conflict ~conflict nv acc) empty l

  let to_list = Set.elements

  let to_list_map = Set.to_list_map

  let names t =
    fold (fun nv acc -> Name.Set.add nv.name acc) t Name.Set.empty

  let strict_union = Set.union

  let to_string = Set.to_string

  module Op = struct
    let (++) t1 t2 = union t1 t2
    let (--) = diff
    let (%%) = inter
  end
end
