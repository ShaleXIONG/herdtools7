Explicit endpoints require at least one MemTag context.
  $ mcat2config7 --conf -mode memtag -prune rmw -prune pos_w --let explicit memtag-with.cat
  ### explicit
  -safe DpDatadW
  -relax [[@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],DpDatadW,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpDatadW,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?]

Implicit tag reads use directional Tag-obs contexts without state pruning.
  $ mcat2config7 --conf -mode memtag -prune rmw --let implicit_start --let implicit_end memtag-with.cat
  ### implicit_start
  -relax [@with([[T,Rfe]|[T,Coe]]),Pos*W,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]
  
  ### implicit_end
  -relax [[@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],DpAddr,@with([[Fre,T]|[Coe,T]])]

Internal explicit tags remain annotations between non-communication edges.
  $ mcat2config7 --conf -mode memtag -prune rmw --let internal_tag memtag-with.cat
  ### internal_tag
  -relax [[@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],DpData*W,T,Po*WW,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]]

Communication endpoints use concrete tags and allow implicit reads to belong to writes.
  $ mcat2config7 --conf -mode memtag -prune rmw --let tag_obs --let tag_obs_end memtag-with.cat
  ### tag_obs
  -relax [T,[Rfe|Coe]]
  
  ### tag_obs_end
  -relax [[Fre|Coe],T]

The default translation has no MemTag contexts.
  $ mcat2config7 --conf -prune rmw -prune pos_w --let explicit --let implicit_start --let implicit_end memtag-with.cat
  ### explicit
  -safe DpDatadW
  
  ### implicit_start
  
  ### implicit_end

State pruning uses the existing implicit-event state representation.
  $ mcat2config7 --conf -mode memtag -prune rmw -prune communication_state --let implicit_start --let implicit_end memtag-with.cat
  ### implicit_start
  -relax [@state(ImpTagR),Pos*W,T]
  
  ### implicit_end
  -relax [T?,DpAddr,@state(ImpTagR)]

VMSA endpoints retain their annotations; relaxation classification currently covers MemTag only.
  $ mcat2config7 --conf -mode vmsa -prune rmw --let vmsa_only memtag-with.cat
  ### vmsa_only
  -safe [Pte,Po*RW,PteV1]

RMW expansion keeps the source implicit-read requirement at the suffix boundary.
  $ mcat2config7 --conf -mode memtag --let implicit_end memtag-with.cat
  ### implicit_end
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,[LxSx|Amo.Safe],DpAddr,[LxSx|Amo.Safe]?,@with([[Fre,T]|[Coe,T]])]
  -relax [[@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],DpAddr,[LxSx|Amo.Safe]?,@with([[Fre,T]|[Coe,T]])]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),[LxSx|Amo.Safe],T,DpAddr,[LxSx|Amo.Safe]?,@with([[Fre,T]|[Coe,T]])]

Internal communication boundaries supply concrete tag annotations.
  $ mcat2config7 --conf -mode memtag -prune rmw --let internal_communication memtag-with.cat
  ### internal_communication
  -relax [[@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],DpData*W,T,Rfe,T]

Boundary communication endpoints do not receive RMW expansion alternatives.
  $ mcat2config7 --conf -mode memtag -prune communication --let explicit_observation memtag-with.cat
  ### explicit_observation
  -safe Rfe
  -relax [T,Rfe,T]

Alternative endpoint contexts form one optional with predicate.
  $ mcat2config7 --conf -mode memtag -prune rmw --let open_target memtag-with.cat
  ### open_target
  -safe DpAddr
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DpAddr,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpAddr,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]

Ordinary control/ISB routes remain safe when MemTag mode is enabled.
  $ mcat2config7 --conf -mode memtag -prune communication -prune dpctrl --let ifb memtag-with.cat
  ### ifb
  -safe [DpCtrl*R,ISB,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  -safe [Hat?,[LxSx|Amo.Safe],DpCtrl*R,ISB,[LxSx|Amo.Safe]?,@after([ExpObs|Hat])]
  -relax [Hat?,[LxSx|Amo.Safe],DpCtrl*R,ISB,[LxSx|Amo.Safe]?,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,[LxSx|Amo.Safe]?,DpCtrl*R,ISB,[LxSx|Amo.Safe]?,[@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [[Hat?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?],[LxSx|Amo.Safe],DpCtrl*R,T,ISB,T,[LxSx|Amo.Safe],[@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [[Hat?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],[LxSx|Amo.Safe],T,DpCtrl*R,ISB,[LxSx|Amo.Safe]?,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [[Hat?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],[LxSx|Amo.Safe],T,DpCtrl*R,T,ISB,T,[LxSx|Amo.Safe],[@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [[@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?|@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])],DpCtrl*R,T,ISB,T,[LxSx|Amo.Safe],[@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DpCtrl*R,ISB,[LxSx|Amo.Safe]?,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])|@with([[Fre,T]|[Coe,T]])]]

Communication-state pruning uses states rather than MemTag contexts.

  $ mcat2config7 --conf -mode memtag -prune rmw -prune communication_state --let ifb memtag-with.cat
  ### ifb
  -safe [DpCtrl,ISB,@state(EndExpM)]
  -relax [T,DpCtrl,ISB,[@state(ImpTagR)|@state(ImpTagW)]?,@state(EndExpM)]
  -relax [DpCtrl,ISB,[@state(ImpTagR)|@state(ImpTagW)],@state(EndExpM)]
  -relax [T?,DpCtrl,T,ISB,@state(EndExpM)]

Starting and ending MemTag contexts combine independently with communication pruning.

  $ mcat2config7 --conf -mode memtag -prune rmw -prune communication --let full_fence memtag-with.cat
  ### full_fence
  -safe [ExpObs,DMB.SY***,@after([ExpObs|Hat])]
  -relax [ExpObs,DMB.SY***,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]])?,DMB.SY***,[@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]]
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),DMB.SY***,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@after([ExpObs|Hat])|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]]

State requirements use the same original endpoint through RMW expansion.

  $ mcat2config7 --conf -mode memtag -prune communication_state --let implicit_end memtag-with.cat
  ### implicit_end
  -relax [T?,DpAddr,[LxSx|Amo.Safe]?,@state(ImpTagR)]
  -relax [@state(EndExpM)?,Hat?,T,[LxSx|Amo.Safe],T,DpAddr,[LxSx|Amo.Safe]?,@state(ImpTagR)]
  -relax [@state(EndExpM)?,Hat?,[LxSx|Amo.Safe],DpAddr,[LxSx|Amo.Safe]?,@state(ImpTagR)]

Both communication policies contribute alternatives when requested together.

  $ mcat2config7 --conf -mode memtag -prune rmw -prune communication -prune communication_state --let ifb memtag-with.cat
  ### ifb
  -safe [DpCtrl,ISB,[@after([ExpObs|Hat])|@state(EndExpM)]]
  -relax [T,DpCtrl,ISB,[@state(ImpTagR)|@state(ImpTagW)]?,[@after([ExpObs|Hat])|@state(EndExpM)]]
  -relax [DpCtrl,ISB,[@state(ImpTagR)|@state(ImpTagW)],[@after([ExpObs|Hat])|@state(EndExpM)]]
  -relax [T?,DpCtrl,T,ISB,[@after([ExpObs|Hat])|@state(EndExpM)]]

Source RMW and AMO endpoints are marked in the parsed IR and survive expansion pruning.

  $ cat > adjacency.cat <<'CAT'
  > "RMW adjacency"
  > let existing_rmw = [Exp & R]; rmw; [Exp & W]
  > let existing_amo = [Exp & R]; amo; [Exp & W]
  > CAT
  $ mcat2config7 --dump tree --conf -prune rmw --let existing_rmw --let existing_amo adjacency.cat | sed '/^$/d'
  (existing_rmw)
    [Exp&R{is_adjacent_to_rmw}]; rmw; [Exp&W{is_adjacent_to_rmw}]
  (existing_amo)
    [Exp&R{is_adjacent_to_rmw}]; amo; [Exp&W{is_adjacent_to_rmw}]
  ### existing_rmw
  -safe [LxSx|Amo.Safe]
  ### existing_amo
  -safe Amo.Safe

Implicit RMW expansion copies the effect kind, field and direction.

  $ mcat2config7 --log translation:debug --conf -mode memtag --let implicit_start memtag-with.cat 2>&1 | grep -F -o '[Imp&Tag&R{is_adjacent_to_rmw}]; rmw; [Imp&Tag&R{is_adjacent_to_rmw}]' | sort -u
  [Imp&Tag&R{is_adjacent_to_rmw}]; rmw; [Imp&Tag&R{is_adjacent_to_rmw}]

Explicit tag and TTD accesses use the ordinary read/write expansion.

  $ cat > fields.cat <<'CAT'
  > "Explicit field expansion"
  > let tag = [Exp & Tag & W]; po; [Exp & W]
  > let ttd = [Exp & TTD & W]; po; [Exp & W]
  > CAT
  $ mcat2config7 --log translation:debug --conf --let tag --let ttd fields.cat 2>&1 | grep -oE '\[Exp&(Tag|TTD)&R\{is_adjacent_to_rmw\}\]; rmw; \[Exp&(Tag|TTD)&W\{is_adjacent_to_rmw\}\]' | sort -u
  [Exp&TTD&R{is_adjacent_to_rmw}]; rmw; [Exp&TTD&W{is_adjacent_to_rmw}]
  [Exp&Tag&R{is_adjacent_to_rmw}]; rmw; [Exp&Tag&W{is_adjacent_to_rmw}]
