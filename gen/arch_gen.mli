(****************************************************************************)
(*                           the diy toolsuite                              *)
(*                                                                          *)
(* Jade Alglave, University College London, UK.                             *)
(* Luc Maranget, INRIA Paris-Rocquencourt, France.                          *)
(*                                                                          *)
(* Copyright 2010-present Institut National de Recherche en Informatique et *)
(* en Automatique and the authors. All rights reserved.                     *)
(*                                                                          *)
(* This software is governed by the CeCILL-B license under French law and   *)
(* abiding by the rules of distribution of free software. You can use,      *)
(* modify and/ or redistribute the software under the terms of the CeCILL-B *)
(* license as circulated by CEA, CNRS and INRIA at the following URL        *)
(* "http://www.cecill.info". We also give a copy in LICENSE.txt.            *)
(****************************************************************************)

open Gen_common

module type S =
  sig
    include ArchBase.S
    module ScopeGen:ScopeGen.S
    include Fence.S
    module Location : Base.Location.S with type loc_reg = reg and type loc_global = string
    include Atom.S with type Value.location = Location.location
    (* Value is `included` from `Atom.S` *)
    include ArchExtra_gen.S with type arch_reg = reg
      and type arch_atom = atom and module Location := Location and module Value := Value
  end
