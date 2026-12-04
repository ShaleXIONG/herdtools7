Modes remain disabled unless selected.

  $ mcat2config7 --conf -prune rmw --let tag --let plain modes.cat
  ### tag
  
  ### plain
  -safe PosWR

Explicit tag accesses are enabled by MemTag.

  $ mcat2config7 --conf -mode memtag -prune rmw --let tag modes.cat
  ### tag
  -relax [T,PosWR,T]

Implicit tag reads match ordinary backing accesses in both directions.

  $ mcat2config7 --conf -mode memtag -prune rmw --let implicit modes.cat
  ### implicit
  -safe Po**W
  -relax [Po**W,T]

Implicit endpoint expansion retains its kind and access field.

  $ mcat2config7 --conf -mode memtag --let implicit modes.cat
  ### implicit
  -safe [[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]]
  -safe [[LxSx|Amo.Safe]?,Po**W]
  -relax [[LxSx|Amo.Safe]?,Po**R,T,[LxSx|Amo.Safe],T]
  -relax [[LxSx|Amo.Safe]?,Po**W,T]
