Modes remain disabled unless selected.

  $ mcat2config7 --conf -prune rmw --let tag --let plain modes.cat
  ### tag
  
  ### plain
  -safe PosWR

Explicit tag accesses are enabled by MemTag.

  $ mcat2config7 --conf -mode memtag -prune rmw --let tag modes.cat
  ### tag
  -relax [T,PosWR,T]
