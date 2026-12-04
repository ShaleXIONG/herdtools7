Modes remain disabled unless selected.

  $ mcat2config7 --conf -prune rmw --let tag --let plain modes.cat
  ### tag
  
  ### plain
  -safe PosWR

Explicit tag accesses are enabled by MemTag.

  $ mcat2config7 --conf -mode memtag -prune rmw --let tag modes.cat
  ### tag
  -relax [@with([T|[T,ExpObs,T]|[Fre,T]|[Coe,T]]),PosWR,@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]

Implicit tag reads match ordinary backing accesses in both directions.

  $ mcat2config7 --conf -mode memtag -prune rmw --let implicit modes.cat
  ### implicit
  -relax [@with([[T,Rfe]|[T,Coe]]),Po**W,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]]

Implicit endpoint expansion retains its kind and access field.

  $ mcat2config7 --conf -mode memtag --let implicit modes.cat
  ### implicit
  -relax [@with([[T,Rfe]|[T,Coe]]),[LxSx|Amo.Safe]?,Po**R,T,[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]
  -relax [@with([[T,Rfe]|[T,Coe]]),[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe],@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?]
  -relax [@with([[T,Rfe]|[T,Coe]]),[LxSx|Amo.Safe]?,Po**W,[@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])?|@with([T|[T,ExpObs,T]|[T,Rfe]|[T,Coe]])]]
