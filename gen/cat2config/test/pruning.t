Fenced control-to-write dependencies are pruned independently.

  $ mcat2config7 -prune rmw -prune dpctrl --set-libdir ./libdir --let IFB-ob libdir/aarch64.cat
  [DpCtrl*R,ISB]
  [DpCtrlCsel*R,ISB]
  [DpAddr,ISB***]
  [DpAddrCsel,ISB***]
  [[DSB.LD*R*|DSB.ST*W*|DSB.SY***],ISB]

Redundant DSB and ISB combinations are pruned independently.

  $ mcat2config7 -prune rmw -prune dsb-ob --set-libdir ./libdir --let IFB-ob libdir/aarch64.cat
  [DpCtrl,ISB]
  [DpCtrlCsel,ISB]
  [DpAddr,ISB***]
  [DpAddrCsel,ISB***]
