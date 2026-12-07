(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2025 Arm Limited and/or its affiliates                         *)
(* <open-source-office@arm.com>                                             *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

open Gen_common
module Log = (val Logs.src_log (Logs.Src.create "translation") : Logs.LOG)
module UList = Util.List
module A = AArch64Arch_gen.Make (AArch64Arch_gen.Config)

module EdgeConfig = struct
  include Edge.Config

  let wildcard = true
end

module E = Edge.Make (EdgeConfig) (A : Fence.S) (A : Atom.S)
module R = Relax.Make (A) (E)

type prune = Rmw | PosW | Dpctrl | DsbOb | CommunicationObs | CommunicationState

type mode = Memtag | Vmsa | Ifetch
type output_kind = Safe | Relax

let prune_all = [Rmw; PosW; Dpctrl; DsbOb; CommunicationObs]

let merge_dir_opt d1 d2 =
  let open Code in
  match (d1, d2) with
  | Irr, Dir d | Dir d, Irr -> Some (Dir d)
  | Dir d1, Dir d2 -> if d1 = d2 then Some (Dir d1) else None
  | Irr, Irr -> Some Irr
  | NoDir, _ | _, NoDir -> None

let merge_atomo_opt a1 a2 =
  match (a1, a2) with
  | None, Some _ -> Some a2
  | Some _, None -> Some a1
  | None, None -> Some None
  | Some a1, Some a2 -> (
      match A.merge_atoms a1 a2 with None -> None | Some _ as a -> Some a)

let get_ie edge =
  let open E in
  let open Code in
  match edge with
  | Id | Po _ | Dp _ | Fenced _ | Rmw _ -> Int
  | Communication (_, ie) -> ie
  | Leave _ | Back _ | Hat -> Ext
  | Insert _ | Store | Node _ -> Int

let get_sd (edge : E.tedge) =
  match edge with
  | Po (sd, _, _) | Dp (_, sd, _) | Fenced (_, sd, _, _) -> sd
  | Leave _ | Back _ | Hat | Id | Communication _ | Rmw _ -> Same
  | Insert _ | Store | Node _ -> raise (Invalid_argument "Unexpected edge kind")

let set_src (extr : Code.extr) (e : E.edge) : E.edge =
  match extr with Code.Dir dir -> E.set_src dir e | _ -> e

let set_tgt (extr : Code.extr) (e : E.edge) : E.edge =
  match extr with Code.Dir dir -> E.set_tgt dir e | _ -> e

type tedge_head = Concrete of E.tedge | Macro of string
type tedge = { head : tedge_head; insert : E.fence option }

let mk_tedge edge = { head = Concrete edge; insert = None }
let mk_macro name = { head = Macro name; insert = None }
let mk_macro_insert name insert = { head = Macro name; insert = Some insert }

let is_fence_macro name =
  A.fold_all_fences
    (fun f found -> found || String.equal (A.pp_fence f) name)
    false

let filter_by_ie ie = function
  | { head = Macro name; _ } ->
      Warn.fatal "Macro %s must be unfolded before filter_by_ie" name
  | { head = Concrete _; _ } as tedge when Option.is_none ie -> [ tedge ]
  | { head = Concrete edge; _ } as tedge ->
      let e_ie = get_ie edge in
      if Some e_ie = ie then [ tedge ] else []

let filter_by_sd (sd : Code.sd option) = function
  | { head = Macro name; _ } ->
      Warn.fatal "Macro %s must be unfolded before filter_by_sd" name
  | { head = Concrete _; _ } as tedge when Option.is_none sd -> [ tedge ]
  | { head = Concrete edge; _ } as tedge -> (
      let e_sd = get_sd edge in
      match sd with
      | None -> assert false
      | Some sd -> if sd = e_sd then [ tedge ] else [])

(* Keep macros in macro form unless Relax can parse them to a singleton edge.
   Communication macros receive their internal/external suffix directly, for
   example `Fr & ext` becomes `Fre`.  Dp macros receive their explicit
   location/destination suffix when one of those constraints is present, for
   example `DpData` becomes `DpData*W`.  Po macros receive the explicit
   location/source/destination suffix when needed, for example `Po` becomes
   `Po**W` or `PosWR`.  Fence macros always receive that suffix, so an
   unconstrained fence is printed as, for example, `DMB.SY***`. *)
let filter_macro sd ie src tgt tedge name =
  let pp_sd_option = function None -> "*" | Some sd -> Code.pp_sd sd in
  let name =
    match name with
    | "Fr" | "Co" | "Rf" -> (
        match ie with
        | None -> name
        | Some ie -> Format.sprintf "%s%s" name (Code.pp_ie ie))
    | name when Base.Misc.is_prefix "Dp" name && (Option.is_some sd || tgt <> Code.Irr) ->
        Format.sprintf "%s%s%s" name (pp_sd_option sd) (Code.pp_extr tgt)
    | "Po" when Option.is_some sd || src <> Code.Irr || tgt <> Code.Irr ->
        Format.sprintf "Po%s%s%s" (pp_sd_option sd) (Code.pp_extr src)
          (Code.pp_extr tgt)
    | name when is_fence_macro name ->
        Format.sprintf "%s%s%s%s" name (pp_sd_option sd) (Code.pp_extr src)
          (Code.pp_extr tgt)
    | _ -> name
  in
  let head =
    match R.parse_expand_relaxs (Ast.One name) with
    | [] -> Warn.fatal "Macro %s expands to no relaxation" name
    | [ [ { E.edge; a1 = None; a2 = None } ] ] -> Concrete edge
    | _ -> Macro name
  in
  [ { tedge with head } ]

let filter_tedge sd ie src tgt tedge =
  let filter tedges =
    tedges
    |> List.concat_map (filter_by_sd sd)
    |> List.concat_map (filter_by_ie ie)
  in
  match tedge with
  | { head = Concrete _; _ } -> filter [ tedge ]
  | { head = Macro name; _ } -> filter_macro sd ie src tgt tedge name

(* Partial structures

   Translation from cat relations of the form `r_1 & r_2 & ... & r_n` into diy
   relaxations is done by assigning a "partial" diy edge to each `r_i`, then
   combining these partial edges into a proper diy edge (if possible).

   Note that cat relations may not always correspond to a diy edge. Some, like
   `loc` or `ext`, represent _properties_ of edges. Hence the need for
   "partial" edges in this building process.

   Identity relations `[e_1 & e_2 & ... & e_n]` are mapped to diy edge
   extremities in a similar way, by iteratively building partial effects.
*)
type partial_effect = {
  extr : Code.extr;
  atom : E.atom option;
  explicit_mem : bool;
}

type partial_edge = {
  tedges : tedge list option;
  ie : Code.ie option;
  sd : Code.sd option;
}

type prim_set = Ir.prim_set
type prim_rel = Ir.prim_rel
type seq_item = Ir.seq_item

let initial_effect : partial_effect =
  { extr = Code.Irr; atom = None; explicit_mem = false }

let initial_edge : partial_edge = { tedges = None; ie = None; sd = None }

let apply_prim_set : partial_effect -> prim_set -> partial_effect option =
  let build_dir_eff eff d =
    match merge_dir_opt eff.extr (Code.Dir d) with
    | Some extr -> Some { eff with extr; explicit_mem = true }
    | None -> None
  in
  let build_atom_eff eff a =
    Option.map
      (fun atom -> { eff with atom; explicit_mem = true })
      (merge_atomo_opt eff.atom (Some a))
  in
  let open A.StructuredAtom in
  let translate_plain eff = function
    | Ir.Direction Ir.R -> build_dir_eff eff Code.R
    | Ir.Direction Ir.W -> build_dir_eff eff Code.W
    | Ir.Direction Ir.M -> Some { eff with explicit_mem = true }
    | Ir.Acq_rel Ir.A ->
        Option.bind (build_dir_eff eff Code.R) (fun eff ->
            build_atom_eff eff (OrdinaryAccess `Acquire))
    | Ir.Acq_rel Ir.Q ->
        Option.bind (build_dir_eff eff Code.R) (fun eff ->
            build_atom_eff eff (OrdinaryAccess `AcquirePC))
    | Ir.Acq_rel Ir.L ->
        Option.bind (build_dir_eff eff Code.W) (fun eff ->
            build_atom_eff eff (OrdinaryAccess `Release))
  in
  fun eff x ->
    match x with
    | Event { kind = Some Imp; _ } ->
        Some { eff with explicit_mem = true }
    | Event { access = Any direction; _ } ->
        translate_plain eff (Ir.Direction direction)
    | Event { access = Plain direction; _ } ->
        translate_plain eff direction
    | Event { access = TTD direction | Tag direction | Instr direction; _ } ->
        translate_plain eff (Ir.Direction direction)
    | _ -> None

let build_effect : partial_effect -> prim_set list -> partial_effect option =
  UList.fold_left_opt apply_prim_set

let build_event =
  List.fold_left
    (fun event -> function
      | Ir.Event next ->
          Some
            (match event with
            | None -> next
            | Some event -> Ir.merge_events event next)
      | _ -> event)
    None

let build_tedges : prim_rel -> tedge list = function
  | Prim "po" -> [ mk_macro "Po" ]
  | Prim "fr" -> [ mk_macro "Fr" ]
  | Prim "co" -> [ mk_macro "Co" ]
  | Prim "rf" -> [ mk_macro "Rf" ]
  | Fence f -> [ mk_macro (A.pp_fence (A.Barrier f)) ]
  | Prim "amo" -> [ mk_macro "Amo.Safe" ]
  | Prim "lxsx" -> [ mk_tedge (E.Rmw A.RMW.LrSc) ]
  | Prim "rmw" -> [ mk_tedge (E.Rmw A.RMW.LrSc); mk_macro "Amo.Safe" ]
  | Prim "rmw-noret" ->
      [ mk_tedge (E.Rmw A.RMW.LrSc); mk_macro "Amo.SafeNoReturn" ]
  | Prim "addr" -> [ mk_macro "DpAddr" ]
  | Prim "ctrl" -> [ mk_macro "DpCtrl" ]
  | Prim "data" -> [ mk_macro "DpData" ]
  | Prim "pick-addr-dep" -> [ mk_macro "DpAddrCsel" ]
  | Prim "pick-ctrl-dep" -> [ mk_macro "DpCtrlCsel" ]
  | Prim "pick-data-dep" -> [ mk_macro "DpDataCsel" ]
  | _ -> []

let apply_prim_rel (ed : partial_edge) (r : prim_rel) : partial_edge option =
  let tedges = build_tedges r in
  if tedges <> [] && ed.tedges = None then Some { ed with tedges = Some tedges }
  else
    match r with
    | Prim ("loc" | "same-loc") when ed.sd <> Some Code.Diff ->
        Some { ed with sd = Some Code.Same }
    | Prim "ext" when ed.ie <> Some Code.Int ->
        Some { ed with ie = Some Code.Ext }
    | _ -> None

let build_edge : partial_edge -> prim_rel list -> partial_edge option =
  UList.fold_left_opt apply_prim_rel

let implied_constraints (l : prim_rel list) :
    prim_set list * prim_rel list * prim_set list =
  let loc : prim_rel = Prim "same-loc" in
  l
  |> List.map (fun (x : prim_rel) ->
      match x with
      | Prim "fr" ->
          ( [ Ir.Event { Ir.default_event with access = Any R } ],
            [ loc ],
            [ Ir.Event { Ir.default_event with access = Any W } ] )
      | Prim "rf" ->
          ( [ Event { Ir.default_event with access = Any W } ],
            [ loc ],
            [ Event { Ir.default_event with access = Any R } ] )
      | Prim "co" ->
          ( [ Event { Ir.default_event with access = Any W } ],
            [ loc ],
            [ Event { Ir.default_event with access = Any W } ] )
      | Prim "amo" ->
          ( [ Event { Ir.default_event with access = Any R } ],
            [ loc ],
            [ Event { Ir.default_event with access = Any W } ] )
      | Prim ("rmw" | "rmw-noret") ->
          ([], [ loc ], [])
      (* These primitives stand for the standard aarch64deps.cat definitions:
         data has explicit endpoints; addr and ctrl have an explicit source. *)
      | Prim ("data" | "pick-data-dep") ->
          ( [ Event { Ir.default_event with kind = Some Ir.Exp; access = Any R } ],
            [],
            [ Event { Ir.default_event with kind = Some Ir.Exp; access = Any W } ] )
      | Prim ("ctrl" | "addr" | "pick-ctrl-dep" | "pick-addr-dep") ->
          ([ Event { Ir.default_event with kind = Some Ir.Exp; access = Any R } ], [], [])
      | _ -> ([], [], []))
  |> List.fold_left
       (fun (x, y, z) (x', y', z') -> (x @ x', y @ y', z @ z'))
       ([], [], [])

type relax_item = Concrete of E.edge | Macro of string

(* [relax] is the final factored form consumed by the pretty-printer. *)
type relax = (string, relax_item) Ast.t
type output = { kind : output_kind; relax : relax }

(* Predicate ASTs remain opaque while plain edges pass through the concrete,
   prune, and refold stages. *)
type 'edge predicate_edge = Plain of 'edge | Predicate of relax

(* [concrete_relax] contains only concrete plain edges and is the input to
   pruning and macro refolding. *)
type concrete_relax = E.edge predicate_edge list

(* [macro_relax] is macro-capable: its plain edges have been wrapped as
   [Concrete] and may subsequently be replaced with [Macro] leaves. *)


type macro_relax = relax_item predicate_edge list

module PredicateShapeMap = Map.Make (struct
  type t = int * (int * relax) list
  let compare = compare
end)

let compare_relax_item lhs rhs =
  match (lhs, rhs) with
  | Concrete lhs, Concrete rhs -> E.compare lhs rhs
  | Concrete _, Macro _ -> -1
  | Macro _, Concrete _ -> 1
  | Macro lhs, Macro rhs -> String.compare lhs rhs

let rec compare_relax lhs rhs =
  let rank = function
    | Ast.One _ -> 0
    | Ast.Opt _ -> 1
    | Ast.Seq _ -> 2
    | Ast.Choice _ -> 3
    | Ast.Predicate _ -> 4
  in
  match Base.Misc.int_compare (rank lhs) (rank rhs) with
  | 0 -> begin
      match (lhs, rhs) with
      | Ast.One lhs, Ast.One rhs -> compare_relax_item lhs rhs
      | Ast.Opt lhs, Ast.Opt rhs -> compare_relax lhs rhs
      | Ast.Seq lhs, Ast.Seq rhs | Ast.Choice lhs, Ast.Choice rhs ->
          List.compare compare_relax lhs rhs
      | Ast.Predicate (lpred, lrelax), Ast.Predicate (rpred, rrelax) ->
          Base.Misc.pair_compare String.compare compare_relax (lpred, lrelax)
            (rpred, rrelax)
      | _, _ -> assert false
    end
  | order -> order

let compare_folded_edge lhs rhs =
  match (lhs, rhs) with
  | Plain lhs, Plain rhs -> compare_relax_item lhs rhs
  | Plain _, Predicate _ -> -1
  | Predicate _, Plain _ -> 1
  | Predicate lhs, Predicate rhs -> compare_relax lhs rhs

let compare_folded_relax = List.compare compare_folded_edge

let concat_relax (relaxs : relax list) : relax =
  let items =
    List.concat_map
      (function Ast.Seq items -> items | item -> [ item ])
      relaxs
  in
  let items =
    List.fold_right
      (fun item items ->
        match (item, items) with
        | Ast.One (Concrete e1), Ast.One (Concrete e2) :: _
          when E.is_id e1.edge && E.compare e1 e2 = 0 ->
            items
        | _ -> item :: items)
      items []
  in
  match items with [ item ] -> item | items -> Ast.Seq items

(* For example, wrapping `Macro "Po"` with `L` and `A` produces the
   relaxation `[L,Po,A]`. *)
let insert_choice prefix choice suffix =
  prefix @ List.map (fun edge -> Plain (Concrete edge)) choice @ suffix

let find_sized_window_with_prefix_suffix size predicate list =
  let rec take count window = function
    | suffix when count = 0 -> Some (List.rev window, suffix)
    | [] -> None
    | item :: suffix -> take (count - 1) (item :: window) suffix
  in
  let rec do_rec rev_prefix = function
    | [] -> None
    | item :: suffix as list -> (
        match take size [] list with
        | None -> None
        | Some (window, suffix_after_window) ->
            let prefix = List.rev rev_prefix in
            if predicate prefix window suffix_after_window then
              Some (prefix, suffix_after_window)
            else do_rec (item :: rev_prefix) suffix)
  in
  if size <= 0 then invalid_arg "find_sized_window_with_prefix_suffix"
  else do_rec [] list

(* All choices have the same size. For each relaxation, consider every
   position where a choice could occur and retain its surrounding prefix and
   suffix. The window itself need not be inspected: rebuilding the relaxation
   with every choice and finding all of them in [relaxs] proves that the full
   macro family occurs in this context. Return the first such context. *)
let find_common_prefix_suffix choices relaxs =
  let size = List.length (R.Set.choose choices) in
  let relax_table = Hashtbl.create (List.length relaxs) in
  List.iter (fun relax -> Hashtbl.replace relax_table relax ()) relaxs;
  List.find_map
    (fun relax ->
      find_sized_window_with_prefix_suffix size
        (fun prefix _window suffix ->
          R.Set.for_all
            (fun choice ->
              Hashtbl.mem relax_table (insert_choice prefix choice suffix))
            choices)
        relax)
    relaxs

let replace_macro_once name choices relaxs =
  let candidate = find_common_prefix_suffix choices relaxs in
  match candidate with
  | None -> None
  | Some (prefix, suffix) ->
      let matched = Hashtbl.create (R.Set.cardinal choices) in
      let () =
        R.Set.fold
          (fun choice () ->
            Hashtbl.replace matched (insert_choice prefix choice suffix) ())
          choices ()
      in
      let replacement = prefix @ (Plain (Macro name) :: suffix) in
      let relaxs =
        List.filter (fun relax -> not (Hashtbl.mem matched relax)) relaxs
      in
      Some (List.sort compare_folded_relax (replacement :: relaxs))

let fold_macro (name, choices) relaxs =
  let rec do_rec relaxs =
    match replace_macro_once name choices relaxs with
    | None -> relaxs
    | Some relaxs -> do_rec relaxs
  in
  do_rec relaxs

let characteristic_macros =
  [
    ( "Amo.SafeNoReturn",
      R.parse_expand_relaxs
        (Ast.Choice
           [ Ast.One "Amo.Swp"; Ast.One "Amo.Cas"; Ast.One "Amo.LdAdd" ]) );
    ("Amo.Safe", R.parse_expand_relaxs (Ast.One "Amo.Cas"));
  ]

let fold_macros =
  (* Fold broader macros first so smaller overlapping expansions do not consume
     their alternatives. Prefer more choices; lexical order makes equal
     candidates deterministic. *)
  let priority (name, choices) = (-R.Set.cardinal choices, name) in
  let macro_entries =
    R.MacroTable.fold_wildcard
      (fun name relaxs entries ->
        match relaxs with
        | [] -> assert false
        | choice :: choices ->
            let size = List.length choice in
            assert (size > 0);
            assert (
              List.for_all (fun choice -> List.length choice = size) choices);
            (name, R.Set.of_list relaxs) :: entries)
      []
    |> List.sort (fun lhs rhs ->
        Base.Misc.pair_compare Base.Misc.int_compare String.compare (priority lhs)
          (priority rhs))
  in
  let macro_entries =
    List.map
      (fun (name, relaxs) -> (name, R.Set.of_list relaxs))
      characteristic_macros
    @ macro_entries
  in
  fun relaxs ->
    List.fold_left
      (fun relaxs entry -> fold_macro entry relaxs)
      relaxs macro_entries

let unfold_macro =
  let macros =
    R.MacroTable.fold_wildcard
      (fun name relaxs macros ->
        StringMap.add name (R.Set.of_list relaxs) macros)
      StringMap.empty
  in
  fun name ->
    match List.assoc_opt name characteristic_macros with
    | Some relaxs -> relaxs
    | None -> (
        match StringMap.find_opt name macros with
        | Some relaxs -> R.Set.elements relaxs
        | None -> Warn.fatal "Unknown macro %s" name)

(* Contexts required at the beginning and end of a MemTag relaxation. *)
module MemtagContext = struct
  let one name = Ast.One (Macro name)
  let seq names = Ast.Seq (List.map one names)
  let with_context items =
    let context = match items with [item] -> item | _ -> Ast.Choice items in
    Ast.Predicate ("with", context)
  let implicit_start_edges = [ seq ["T";"Rfe"]; seq ["T";"Coe"] ]
  let implicit_end_edges = [ seq ["Fre";"T"]; seq ["Coe";"T"] ]
  let implicit_start = with_context implicit_start_edges
  let implicit_end = with_context implicit_end_edges
  let explicit_start = with_context
      ([ one "T"; seq ["T";"ExpObs";"T"] ] @ implicit_end_edges)
  let explicit_end = with_context
      ([ one "T"; seq ["T";"ExpObs";"T"] ] @ implicit_start_edges)
  let communication_start = with_context (seq ["T";"ExpObs"] :: implicit_end_edges)
  let communication_end = with_context (implicit_start_edges @ [seq ["ExpObs";"T"]])
  let tag = with_context [one "T"]

  let merge lhs rhs =
    let unwrap = function Ast.Opt context -> true,context | context -> false,context in
    let lhs_optional,lhs = unwrap lhs and rhs_optional,rhs = unwrap rhs in
    let choices = function Ast.Choice items -> items | item -> [item] in
    match lhs,rhs with
    | Ast.Predicate ("with", lhs), Ast.Predicate ("with", rhs) ->
        let context = with_context (UList.uniq ~eq:( = ) (choices lhs @ choices rhs)) in
        Some (if lhs_optional || rhs_optional then Ast.Opt context else context)
    | _ -> None

  let rec fold = function
    | Ast.Choice items ->
        let items = List.concat_map (fun item -> match fold item with
          | Ast.Choice items -> items | item -> [item]) items in
        let rec add item = function
          | [] -> [item]
          | head :: rest when head = item -> head :: rest
          | head :: rest -> begin match merge head item with
              | Some merged -> merged :: rest
              | None -> head :: add item rest
              end in
        begin match List.fold_left (fun items item -> add item items) [] items with
        | [item] -> item
        | items -> Ast.Choice items
        end
    | Ast.Seq items -> Ast.Seq (List.map fold items)
    | Ast.Opt item -> begin match fold item with
        | Ast.Opt _ as item -> item
        | item -> Ast.Opt item
        end
    | item -> item
end

(* Reconstruct choices and optional items from flat alternatives so that
   [pp_relax] prints, for example, `[A|Q]` instead of separate `A` and `Q`
   relaxations. *)
let factor_relaxes relaxs =
  let sequence = function Ast.Seq items -> items | item -> [ item ] in
  let merge_optional shorter longer =
    let rec do_rec prefix shorter longer =
      match (shorter, longer) with
      | [], [ extra ] -> Some (List.rev_append prefix [ Ast.Opt extra ])
      | short :: shorter, long :: longer when short = long ->
          do_rec (short :: prefix) shorter longer
      | _, extra :: longer when shorter = longer ->
          Some (List.rev_append prefix (Ast.Opt extra :: shorter))
      | _, _ -> None
    in
    do_rec [] shorter longer
  in
  let merge_optional_relaxes lhs rhs =
    let lhs = sequence lhs and rhs = sequence rhs in
    if List.length lhs + 1 = List.length rhs then
      Option.map concat_relax (merge_optional lhs rhs)
    else if List.length rhs + 1 = List.length lhs then
      Option.map concat_relax (merge_optional rhs lhs)
    else None
  in
  let merge_choices lhs rhs =
    let lhs = sequence lhs and rhs = sequence rhs in
    if List.length lhs <> List.length rhs then None
    else
      let differences =
        List.fold_left2
          (fun differences lhs rhs ->
            if lhs = rhs then differences else (lhs, rhs) :: differences)
          [] lhs rhs
      in
      match differences with
      | [ differing ] ->
          let differing_lhs, differing_rhs = differing in
          let merged =
            List.map2
              (fun lhs rhs ->
                if lhs = rhs then lhs
                else Ast.Choice [ differing_lhs; differing_rhs ])
              lhs rhs
          in
          Some (concat_relax merged)
      | _ -> None
  in
  let rec merge_one merge prefix = function
    | [] -> None
    | relax :: rest ->
        let rec with_relax between = function
          | [] -> merge_one merge (relax :: prefix) rest
          | candidate :: candidates -> begin
              match merge relax candidate with
              | Some merged ->
                  Some
                    (List.rev_append prefix
                       (merged :: List.rev_append between candidates))
              | None -> with_relax (candidate :: between) candidates
            end
        in
        with_relax [] rest
  in
  let rec do_rec relaxs =
    match merge_one merge_choices [] relaxs with
    | Some relaxs -> do_rec relaxs
    | None -> (
        match merge_one merge_optional_relaxes [] relaxs with
        | Some relaxs -> do_rec relaxs
        | None -> relaxs)
  in
  do_rec relaxs

let macro_relax_to_ast relax =
  List.map
    (function Plain item -> Ast.One item | Predicate relax -> relax)
    relax
  |> concat_relax

let fold_relaxes relaxs =
  let macro_relaxs : macro_relax list =
    List.map
      (List.map (function
        | Plain edge -> Plain (Concrete edge)
        | Predicate relax -> Predicate relax))
      relaxs
  in
  let predicate_shape relax =
    let _, predicates =
      List.fold_left
        (fun (position,predicates) -> function
          | Plain _ -> (position + 1,predicates)
          | Predicate predicate ->
              (position,(position,predicate) :: predicates))
        (0,[]) relax in
    match predicates with
    | [] -> (0,[])
    (* The fold prepends predicates, so restore their source order. *)
    | predicates -> (List.length relax,List.rev predicates) in
  let groups =
    List.fold_left
      (fun groups relax ->
        PredicateShapeMap.update (predicate_shape relax)
          (function
            | None -> Some [relax]
            | Some relaxs -> Some (relax :: relaxs))
          groups)
      PredicateShapeMap.empty macro_relaxs in
  PredicateShapeMap.bindings groups
  |> List.concat_map (fun (_,relaxs) -> fold_macros relaxs)
  |> List.sort compare_folded_relax
  |> List.map macro_relax_to_ast |> factor_relaxes
  |> List.map MemtagContext.fold
  |> List.sort compare_relax

let covered_by_pos_star_w = function
  | Plain edge -> begin
      match edge.E.edge with
      | E.Po _ | E.Dp _ | E.Fenced _ ->
          E.loc_sd edge = Code.Same && E.dir_tgt edge = Code.Dir Code.W
      | E.Id | E.Communication _ | E.Rmw _ | E.Leave _ | E.Back _ | E.Hat
      | E.Insert _ | E.Store | E.Node _ ->
          false
    end
  | Predicate _ -> false

let pos_star_w_reference =
  unfold_macro "Pos*W" |> List.map (List.map (fun edge -> Plain edge))

let prune_pow_w_relaxes relaxs =
  let has_two_same_location_po relax =
    let locations =
      List.filter_map
        (function
          | Plain { E.edge = E.Po (sd, _, _); _ } -> Some sd
          | Plain _ | Predicate _ -> None)
        relax
    in
    match locations with [ Code.Same; Code.Same ] -> true | _ -> false
  in
  List.filter
    (fun relax ->
      not (has_two_same_location_po relax)
      && let concrete = List.filter (function Plain _ -> true | Predicate _ -> false) relax in
      match List.filter (function Plain { E.edge = E.Rmw _; _ } -> false | _ -> true) concrete with
      | [edge] -> List.mem concrete pos_star_w_reference || not (covered_by_pos_star_w edge)
      | _ -> true)
    relaxs

let prune_dpctrl_relaxes =
  List.filter (fun relax ->
      let has_dpctrl_w =
        List.exists
          (function
            | Plain { E.edge = E.Dp (dp, _, Code.Dir Code.W); _ } -> begin
                match A.pp_dp dp with "Ctrl" | "CtrlCsel" -> true | _ -> false
              end
            | Plain _ | Predicate _ -> false)
          relax
      in
      let has_insert =
        List.exists
          (function
            | Plain { E.edge = E.Insert _; _ } -> true
            | Plain _ | Predicate _ -> false)
          relax
      in
      not (has_dpctrl_w && has_insert))

let prune_dsb_ob_relaxes =
  List.filter (fun relax ->
      let has_dsb =
        List.exists
          (function
            | Plain
                {
                  E.edge = E.Fenced (A.Barrier (AArch64Base.DSB _), _, _, _);
                  _;
                } ->
                true
            | Plain _ | Predicate _ -> false)
          relax
      in
      let has_isb_insert =
        List.exists
          (function
            | Plain { E.edge = E.Insert (A.Barrier AArch64Base.ISB); _ } -> true
            | Plain _ | Predicate _ -> false)
          relax
      in
      not (has_dsb && has_isb_insert))

let annotation atom = E.{ edge = Id; a1 = Some atom; a2 = Some atom }

let split_annotations item left right =
  let annotations = function None -> [] | Some atom -> [ annotation atom ] in
  annotations left @ [ item ] @ annotations right

let make_explicit_relax left_atom right_atom insert edges =
  let edges =
    match edges with
    | [] -> []
    | first :: rest -> split_annotations first left_atom None @ rest
  in
  let edges =
    match List.rev edges with
    | [] -> []
    | last :: rest -> List.rev rest @ split_annotations last None right_atom
  in
  let edges =
    match insert with
    | None -> edges
    | Some insert -> edges @ [ E.plain_edge (Insert insert) ]
  in
  List.map (fun edge -> Plain edge) edges

let memtag_event event =
  match event.Ir.kind,event.Ir.access with
  | Some Imp,Ir.Tag Ir.R
  | Some Exp,(Ir.Tag _ | Ir.Plain _ | Ir.Any _) -> true
  | _ -> false

let resolve_event event atom =
  match event.Ir.kind with
  | Some Exp ->
      let event_atom = match event.Ir.access with
        | Tag (R | W) -> Some A.StructuredAtom.MemoryTagAccess
        | TTD R -> Some (A.StructuredAtom.PteAccess (A.Read `Plain))
        | TTD W ->
            let fields = A.WPTESet.singleton (A.WPTE.One A.WPTE.VALID) in
            Some (A.StructuredAtom.PteAccess (A.Set (`Plain, fields)))
        | Instr (R | W) -> Some A.StructuredAtom.InstrAccess
        | Any _ | Plain _ | TTD M | Tag M | Instr M -> None in
      merge_atomo_opt atom event_atom
  | Some Imp -> Some atom
  | None -> assert false

let event_access_direction = function
  | Ir.Any direction
  | Plain (Direction direction)
  | TTD direction
  | Tag direction
  | Instr direction ->
      direction
  | Plain (Acq_rel (A | Q)) -> R
  | Plain (Acq_rel L) -> W

let event_access_field = function
  | Ir.Event { access = Plain _; _ } -> Some `Plain
  | Ir.Event { access = TTD _; _ } -> Some `TTD
  | Ir.Event { access = Tag _; _ } -> Some `Tag
  | Ir.Event { access = Instr _; _ } -> Some `Instr
  | Ir.Event { access = Any _; _ } | _ -> None

let propagate_event_access_field field endpoint_constraint =
  match endpoint_constraint with
  | Ir.Event ({ access = Any _ as access; _ } as event) ->
      let direction = event_access_direction access in
      let access =
        match field with
        | `Plain -> Ir.Plain (Ir.Direction direction)
        | `TTD -> Ir.TTD direction
        | `Tag -> Ir.Tag direction
        | `Instr -> Ir.Instr direction
      in
      Ir.Event { event with access }
  | endpoint_constraint -> endpoint_constraint

(* Same-location endpoints refer to the same access field. For example,
   `[Imp & Tag & R]; (po & same-loc); [Exp & W]` refines the right endpoint to
   `[Exp & Tag & W]` while preserving its write direction. *)
let propagate_same_location_constraint left right =
  let find_field sets = List.find_map event_access_field sets in
  match (find_field left, find_field right) with
  | Some left, Some right when left <> right -> None
  | Some field, None ->
      Some (left, List.map (propagate_event_access_field field) right)
  | None, Some field ->
      Some (List.map (propagate_event_access_field field) left, right)
  | _ -> Some (left, right)

let resolve_events modes sd left right =
  let open Util.List.Infix in
  let mode_enabled mode = match modes with
    | None -> false
    | Some modes -> List.mem mode modes in
  let enabled event = match event.Ir.access with
    | Ir.Tag _ -> mode_enabled Memtag
    | Ir.TTD _ -> mode_enabled Vmsa
    | Ir.Instr _ -> mode_enabled Ifetch
    | Ir.Any _ | Ir.Plain _ -> true in
  let* left = List.filter enabled (Ir.expand_event left) in
  let* right = List.filter enabled (Ir.expand_event right) in
  match sd with
  | Some Code.Same -> begin
      match propagate_same_location_constraint
          [ Ir.Event left ] [ Ir.Event right ] with
      | Some ([ Ir.Event left ], [ Ir.Event right ]) -> [ (left, right) ]
      | Some _ -> assert false
      | None -> []
    end
  | Some Code.Diff | None -> [ (left, right) ]

let translate_concrete_edge ~modes ~prune left_atom left_event
    right_atom right_event insert edges =
  let open Util.List.Infix in
  let communication_state = List.mem CommunicationState prune in
  let memtag = not communication_state && match modes with
    | Some modes -> List.mem Memtag modes | None -> false in
  let concrete_communication = memtag && List.exists (function
    | { E.edge = E.Communication (_, Code.Ext); _ } -> true
    | _ -> false) edges in
  let memtag = memtag && not concrete_communication in
  let resolve event atom =
    if memtag && memtag_event event && (event.Ir.is_starting || event.is_ending)
    then Some atom
    else resolve_event event atom in
  let* left_atom = Option.to_list (resolve left_event left_atom) in
  let* right_atom = Option.to_list (resolve right_event right_atom) in
  let* edges = List.map (fun edge -> match edge.E.edge with
    | E.Communication (Code.Rf, ie) when right_event.Ir.kind = Some Imp ->
        [edge; { edge with E.edge = E.Communication (Code.Co, ie) }]
    | E.Communication (Code.Fr, ie) when left_event.Ir.kind = Some Imp ->
        [edge; { edge with E.edge = E.Communication (Code.Co, ie) }]
    | _ -> [edge]) edges |> UList.sequence in
  let relax = make_explicit_relax left_atom right_atom insert edges in
  let events = [left_event;right_event] in
  [relax,events]

let try_match_edge ~modes ~prune
    ~left_event:selected_left_event (left : prim_set list)
    (core : seq_item list) (right : prim_set list) :
    (concrete_relax * Ir.event list * Ir.event) list option =
  let open Util.Option.Infix in
  let* implied_left, pedge, implied_right =
    match core with
    | [ Rel (Inter rs) ] ->
        let implied_left, implied_core, implied_right =
          implied_constraints rs
        in
        let* pedge = build_edge initial_edge (rs @ implied_core) in
        Some (implied_left, pedge, implied_right)
    | [
     Rel (Inter [ Prim "po" ]);
     Set (Inter [ Fence f ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let f =
          match f with None -> AArch64Base.(DSB (SY, FULL)) | Some f -> f
        in
        let tedges = [ mk_macro (A.pp_fence (A.Barrier f)) ] in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | [
     Rel (Inter [ Prim "ctrl" ]);
     Set (Inter [ Fence (Some AArch64Base.ISB) ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let tedges = [ mk_macro_insert "DpCtrl" (A.Barrier AArch64Base.ISB) ] in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | [
     Rel (Inter [ Prim "pick-ctrl-dep" ]);
     Set (Inter [ Fence (Some AArch64Base.ISB) ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let tedges =
          [ mk_macro_insert "DpCtrlCsel" (A.Barrier AArch64Base.ISB) ]
        in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | [
     Rel (Inter [ Prim "po" ]);
     Set (Inter [ Fence (Some f) ]);
     Rel (Inter [ Prim "po" ]);
     Set (Inter [ Fence (Some ins) ]);
     Rel (Inter [ Prim "po" ]);
    ] ->
        let insert = A.Barrier ins in
        let tedges = [ mk_macro_insert (A.pp_fence (A.Barrier f)) insert ] in
        let pedge = { tedges = Some tedges; ie = Some Code.Int; sd = None } in
        Some ([], pedge, [])
    | _ -> None
  in
  let* tedges = pedge.tedges in
  let left, right = (left @ implied_left, right @ implied_right) in
  let* left_constraint = build_event left in
  let* left_event = match selected_left_event with
    | None -> Some left_constraint
    | Some event ->
        if List.mem event (Ir.expand_event left_constraint) then Some event
        else None in
  let left =
    Ir.Event left_event
    :: List.filter (function Ir.Event _ -> false | _ -> true) left in
  let* left = build_effect initial_effect left in
  let* _ = Util.Option.guard left.explicit_mem in
  let* right_event = build_event right in
  let* right = build_effect initial_effect right in
  let* _ = Util.Option.guard right.explicit_mem in
  let events = resolve_events modes pedge.sd left_event right_event in
  let relaxs =
    tedges
    |> List.concat_map (filter_tedge pedge.sd pedge.ie left.extr right.extr)
    |> List.concat_map (fun (tedge : tedge) ->
        let head_relaxs =
          match tedge.head with
          | Macro name -> unfold_macro name
          | Concrete edge ->
              let edge = E.{ edge; a1 = None; a2 = None } in
              let edge = set_src left.extr edge in
              let edge = set_tgt right.extr edge in
              [ [ edge ] ]
        in
        List.concat_map
          (fun edges ->
            List.concat_map
              (fun (left_event, right_event) ->
                List.map
                  (fun (relax,events) -> (relax,events,right_event))
                  (translate_concrete_edge ~modes ~prune left.atom
                     left_event right.atom right_event tedge.insert edges))
              events)
          head_relaxs)
  in
  Some (Util.List.uniq ~eq:( = ) relaxs)

type translation_path = {
  relax : concrete_relax;
  events : Ir.event list;
  left_event : Ir.event option;
}

type state = {
  paths : translation_path list;
  left : prim_set Ir.inter;
  core : seq_item list;
  right : prim_set Ir.inter;
}

let rec fold_with_rest (f : 'acc -> 'a -> 'a list -> 'acc) (acc : 'acc) :
    'a list -> 'acc = function
  | [] -> acc
  | x :: xs ->
      let acc = f acc x xs in
      fold_with_rest f acc xs

let resolve_predicates nfs =
  let source_set (Ir.Inter atoms) = Ir.Inter (List.map (function
    | Ir.Event event -> Ir.Event { event with is_adjacent_to_rmw = false; is_adjacent_communication = false }
    | atom -> atom) atoms) in

  let final_set items =
    match List.rev items with Ir.Set set :: _ -> Some set | _ -> None
  in
  let leading_range_target = function
    | Ir.Set (Inter predicates) :: _ ->
        List.find_map
          (function
            | Ir.Range (Ir.Seq witness) -> final_set witness | _ -> None)
          predicates
    | _ -> None
  in
  let compose lhs rhs =
    match (List.rev lhs, rhs) with
    | Ir.Set lhs_set :: lhs, Ir.Set rhs_set :: rhs ->
        Ir.Seq (List.rev lhs @ [ Ir.Set (Ir.inter lhs_set rhs_set) ] @ rhs)
    | _ -> assert false
  in
  let rec resolve before = function
    | [] -> []
    | (Ir.Union seqs as nf) :: after ->
        let other_candidates =
          List.concat_map (fun (Ir.Union seqs) -> seqs) (before @ after)
        in
        let resolved_new_seqs =
          List.concat_map
            (fun (Ir.Seq range) ->
              match leading_range_target range with
              | None -> []
              | Some target ->
                  List.filter_map
                    (fun (Ir.Seq candidate) ->
                      match final_set candidate with
                      | Some candidate_target ->
                          if source_set candidate_target = source_set target then
                            Some (compose candidate range)
                          else None
                      | None -> None)
                    other_candidates)
            seqs
        in
        Ir.Union (seqs @ resolved_new_seqs) :: resolve (nf :: before) after
  in
  resolve [] nfs

let filter_relations f (Ir.Union seqs) =
  Ir.Union
    (List.map
       (fun (Ir.Seq items) ->
         Ir.Seq
           (List.filter_map
              (function
                | Ir.Rel (Inter rs) -> begin
                    match List.filter f rs with
                    | [] -> None
                    | rs -> Some (Ir.Rel (Inter rs))
                  end
                | item -> Some item)
              items))
       seqs)

let filter_unsupported_relations =
  filter_relations (function
    | Prim ("sca-class" | "intervening") -> false
    | _ -> true)

let state name = Predicate (Ast.Predicate ("state", Ast.One (Macro name)))

let communication_boundaries items =
  let endpoint_needs flag = function
    | Ir.Set (Ir.Inter atoms) :: _ -> List.exists (function
        | Ir.Event event -> flag event | _ -> false) atoms
    | _ -> false in
  endpoint_needs (fun event -> event.Ir.is_starting && event.Ir.need_communication) items,
  endpoint_needs (fun event -> event.Ir.is_ending && event.Ir.need_communication) (List.rev items),
  endpoint_needs (fun event -> event.Ir.is_starting && event.Ir.is_adjacent_to_rmw
    && event.Ir.kind <> Some Ir.Imp) items

let resolve_start_end_event ~modes ~prune items relax events =
  let after_observation =
    Ast.Predicate
      ( "after",
        Ast.Choice
          [ Ast.One (Macro "ExpObs"); Ast.One (Concrete E.(plain_edge Hat)) ] ) in
  let optional_state name =
    Predicate (Ast.Opt (Ast.Predicate ("state", Ast.One (Macro name)))) in
  let optional_hat = Predicate (Ast.Opt (Ast.One (Concrete E.(plain_edge Hat)))) in
  let hat = Plain E.(plain_edge Hat) in
  let prefix,suffix,rmw_prefix = communication_boundaries items in
  let reversed_events = List.rev events in
  let adjacent_communication = function
    | Ir.Set (Ir.Inter atoms) :: _ -> List.exists (function
        | Ir.Event event -> event.is_adjacent_communication | _ -> false) atoms
    | _ -> false in
  let starting_communication = adjacent_communication items in
  let ending_communication = adjacent_communication (List.rev items) in
  let state_mode = List.mem CommunicationState prune in
  let observation_mode = List.mem CommunicationObs prune in
  let has_tag = List.exists (fun event -> match event.Ir.access with
    | Ir.Tag _ -> true | _ -> false) events in
  let boundary start event relax =
    let context = match event.Ir.kind,event.Ir.access with
      | Some Imp,Ir.Tag Ir.R ->
          if start then MemtagContext.implicit_start else MemtagContext.implicit_end
      | _ ->
          let context = match start,event.Ir.is_adjacent_communication with
            | true,true when not event.Ir.need_communication -> MemtagContext.tag
            | false,true when not event.Ir.need_communication -> MemtagContext.tag
            | true,true -> MemtagContext.communication_start
            | true,false -> MemtagContext.explicit_start
            | false,true -> MemtagContext.communication_end
            | false,false -> MemtagContext.explicit_end in
          match event.Ir.access with
          | Ir.Tag _ -> context | _ -> Ast.Opt context in
    let has_concrete_tag = match relax with
      | Plain edge :: _ -> edge = annotation A.StructuredAtom.MemoryTagAccess
      | _ -> false in
    if event.Ir.is_adjacent_communication
       || (has_concrete_tag && event.Ir.kind = Some Ir.Exp) then relax
    else Predicate context :: relax in
  let memtag_mode = has_tag && not state_mode && match modes with
    | Some modes -> List.mem Memtag modes | None -> false in
  let add_if condition item items = if condition then item :: items else items in
  let boundary_state events relax = match events with
    | { Ir.kind = Some Imp; access; _ } :: _ when state_mode ->
        let name = match access with
          | Ir.TTD R -> "ImpTTDR" | TTD W -> "ImpTTDW"
          | Tag R -> "ImpTagR" | Tag W -> "ImpTagW"
          | Instr R -> "ImpInstrR" | Instr W -> "ImpInstrW"
          | Any _ | Plain _ | TTD M | Tag M | Instr M -> assert false in
        state name :: relax
    | _ -> relax in
  let add_start relax =
    let relax = boundary_state events relax in
    let tagged = match events with
      | event :: _ when event.Ir.is_starting -> boundary true event relax
      | _ -> relax in
    []
    |> add_if (observation_mode && starting_communication) relax
    |> add_if (observation_mode && not starting_communication && prefix && not rmw_prefix)
      (Predicate (Ast.One (Macro "ExpObs")) :: relax)
    |> add_if (observation_mode && not starting_communication && prefix && rmw_prefix)
      (Predicate (Ast.Choice [Ast.One (Macro "Hat"); Ast.One (Macro "ExpObs")]) :: relax)
    |> add_if (observation_mode && not starting_communication && not prefix && rmw_prefix)
      (optional_hat :: relax)
    |> add_if (state_mode && rmw_prefix && not prefix)
      (optional_state "EndExpM" :: optional_hat :: relax)
    |> add_if (state_mode && rmw_prefix && prefix)
      (optional_state "EndExpM" :: hat :: relax)
    |> add_if (state_mode && (not rmw_prefix || prefix) && starting_communication)
      (optional_state "EndExpM" :: relax)
    |> add_if (state_mode && (not rmw_prefix || prefix) && not starting_communication && prefix)
      (state "StartExpM" :: relax)
    |> add_if (state_mode && not rmw_prefix && not starting_communication && not prefix)
      relax
    |> add_if memtag_mode tagged
    |> (function [] -> [relax] | start -> start) in
  let add_end relax =
    let relax = boundary_state reversed_events relax in
    let tagged = match reversed_events with
      | event :: _ when event.Ir.is_ending -> boundary false event relax
      | _ -> relax in
    []
    |> add_if (observation_mode && ending_communication) relax
    |> add_if (observation_mode && suffix && not ending_communication)
      (Predicate after_observation :: relax)
    |> add_if (state_mode && ending_communication)
      (optional_state "StartExpM" :: relax)
    |> add_if (state_mode && not ending_communication && suffix)
      (state "EndExpM" :: relax)
    |> add_if (state_mode && not ending_communication && not suffix)
      relax
    |> add_if memtag_mode tagged
    |> (function [] -> [relax] | ending -> ending) in
  let map_relaxation_boundaries relaxs =
    List.concat_map add_start relaxs
    |> List.concat_map (fun relax -> List.map List.rev (add_end (List.rev relax))) in
  map_relaxation_boundaries [relax]

let translate_seq ~modes ~prune (Seq l : seq_item Ir.seq) :
    concrete_relax list =
  let complete starting = function
    | Ir.Rel _ :: _ as items ->
        Ir.Set (Ir.Inter [Ir.Event { Ir.default_event with
          is_starting = starting; is_ending = not starting }]) :: items
    | items -> items in
  let l = complete true l |> List.rev |> complete false |> List.rev in
  let explicit_memory = Ir.Inter [ Ir.Event Ir.default_event ] in
  let st =
    fold_with_rest
      (fun st item rest ->
        match (st.core, item) with
        | [], Ir.Set s ->
            let left = Ir.inter st.left s in
            { st with left }
        | _, Set s ->
            let right = Ir.inter st.right s in
            let st = { st with right } in
            let should_try_match =
              match rest with [] -> true | Rel _ :: _ -> true | _ -> false
            in
            if should_try_match then
              let matched,paths =
                List.fold_left
                  (fun (matched,paths) path ->
                    match
                      try_match_edge ~modes ~prune
                        ~left_event:path.left_event (Ir.get_inter st.left)
                        st.core (Ir.get_inter st.right)
                    with
                    | Some edge_alts ->
                        let paths = List.rev_append
                          (List.map
                             (fun (edge,events,left_event) ->
                               let relax = path.relax @ edge in
                               let previous =
                                 if rest = [] && List.exists Ir.is_rmw st.core then
                                   match List.rev path.events with
                                   | _ :: previous -> List.rev previous
                                   | [] -> []
                                 else path.events in
                               let events = previous @ events in
                               { relax; events;
                                 left_event = Some left_event })
                             edge_alts)
                          paths in
                        true,paths
                    | None -> matched,paths)
                  (false,[]) st.paths in
              if matched then
                let left = st.right in
                let paths = List.sort_uniq compare paths in
                { paths; left; core = []; right = Inter [] }
              else st
            else st
        | core, Rel r ->
            let core =
              if st.right = Inter [] then core @ [ Rel r ]
              else core @ [ Set st.right; Rel r ]
            in
            { st with core; right = Inter [] })
      { paths = [ { relax = []; events = []; left_event = None } ];
        left = explicit_memory; core = []; right = Inter [] }
      (l @ [ Ir.Set explicit_memory ])
  in
  if st.core = [] then
    List.concat_map (fun path ->
      resolve_start_end_event ~modes ~prune l path.relax path.events) st.paths
  else []

let split_safe_relax relaxs =
  let rec has_memtag_predicate = function
    | Ast.Predicate ("with", _)
    | Ast.Predicate ("state", Ast.One (Macro ("ImpTagR" | "ImpTagW"))) -> true
    | Ast.Opt item | Ast.Predicate (_, item) -> has_memtag_predicate item
    | Ast.Seq items | Ast.Choice items -> List.exists has_memtag_predicate items
    | Ast.One _ -> false in
  List.partition (fun relax ->
    not (List.exists (function
      | Plain edge -> edge = annotation A.StructuredAtom.MemoryTagAccess
      | Predicate item -> has_memtag_predicate item) relax)) relaxs

let translate ~modes ~prune ~binding (nf : Ir.rel_nf) : output list =
  Log.info (fun m -> m "Translating component of `%s`" binding);
  Log.debug (fun m -> m "`%s` expression:@.%a" binding Ir.pp_rel_nf nf);
  let nf = Ir.compress nf in
  let nf = Ir.expand_trailing_po nf in
  let nf = Ir.expand_domain_range nf in
  Log.debug (fun m ->
      m "`%s` after expanding domain/range:@.%a" binding Ir.pp_rel_nf nf);
  let nf = filter_unsupported_relations nf in
  let nf = Ir.compress nf |> Ir.mark_boundaries in
  let nf = if List.mem Rmw prune then nf else Ir.expand_rmw nf in
  Log.debug (fun m ->
      m "`%s` after expanding RMW endpoints:@.%a" binding Ir.pp_rel_nf nf);
  let relaxs =
    List.fold_left (fun acc seq -> acc @ translate_seq ~modes ~prune seq) [] (Ir.get_union nf)
  in
  let relaxs = List.sort_uniq compare relaxs in
  let relaxs = if List.mem PosW prune then prune_pow_w_relaxes relaxs else relaxs in
  let relaxs = if List.mem Dpctrl prune then prune_dpctrl_relaxes relaxs else relaxs in
  let relaxs = if List.mem DsbOb prune then prune_dsb_ob_relaxes relaxs else relaxs in
  let safe,mode = split_safe_relax relaxs in
  let finish kind relaxs = List.map (fun relax -> {kind;relax}) (fold_relaxes relaxs) in
  finish Safe safe @ finish Relax mode

let pp_relax_item = function
  | Concrete edge -> E.pp_edge edge
  | Macro name -> name

let output_kind (output : output) = output.kind
let pp_output (output : output) =
  Ast.pp Base.Misc.identity pp_relax_item output.relax
