  $ mcat2config7 --set-libdir ./libdir --conf --dump origin --let ca --let Exp-haz-ob --let haz-ob --let Exp-obs --let DSB-ob --let IFB-ob --let dob --let pob --let aob --let bob --let lwfs libdir/aarch64.cat
  ### ca
  ## fr
  -safe Fr
  ## co
  -safe Co
  
  ### Exp-haz-ob
  ## [Exp & R]; (po & same-loc); [Exp & R]; (ca & ext); [Exp & W]
  -safe [PosRR,[LxSx|Amo.Safe]?,[Fre|Coe]] [[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?,[Fre|Coe]]
  
  ### haz-ob
  ## Exp-haz-ob
  -safe [PosRR,[LxSx|Amo.Safe]?,[Fre|Coe]] [[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?,[Fre|Coe]]
  
  ### Exp-obs
  ## [Exp & M]; (rf & ext); [Exp & M]
  -safe Rfe
  ## [Exp & M]; (ca & ext); [Exp & M]
  -safe [Fre|Coe]
  
  ### DSB-ob
  ## [M]; po; [dsb.full]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe [[LxSx|Amo.Safe]?,DSB.SY***,[LxSx|Amo.Safe]?]
  ## [(Exp & R) \ NoRet]; po; [dsb.ld]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe [DSB.LD*R*,[LxSx|Amo.Safe]?] [[LxSx|Amo.SafeNoReturn],DSB.LD*W*,[LxSx|Amo.Safe]?]
  ## [Exp & W]; po; [dsb.st]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe [[LxSx|Amo.Safe]?,DSB.ST*W*,[LxSx|Amo.Safe]?]
  
  ### IFB-ob
  ## [Exp & R]; ctrl; [IFB]; po
  -safe [[LxSx|Amo.Safe]?,DpCtrl,ISB,[LxSx|Amo.Safe]?]
  ## [Exp & R]; pick-ctrl-dep; [IFB]; po
  -safe [[LxSx|Amo.Safe]?,DpCtrlCsel,ISB,[LxSx|Amo.Safe]?]
  ## [Exp & R]; addr; [Exp & M]; po; [IFB]; po
  -safe [[LxSx|Amo.Safe]?,DpAddr,[LxSx|Amo.Safe]?,ISB***,[LxSx|Amo.Safe]?]
  ## [Exp & R]; pick-addr-dep; [Exp & M]; po; [IFB]; po
  -safe [[LxSx|Amo.Safe]?,DpAddrCsel,[LxSx|Amo.Safe]?,ISB***,[LxSx|Amo.Safe]?]
  ## DSB-ob; [IFB]; po
  -safe [LxSx,[DSB.LD*W*|DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?] [Amo.Safe,[DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?] [Amo.SafeNoReturn,DSB.LD*W*,ISB,[LxSx|Amo.Safe]?] [[DSB.LD*R*|DSB.ST*W*|DSB.SY***],ISB,[LxSx|Amo.Safe]?]
  
  ### dob
  ## addr
  -safe DpAddr
  ## data
  -safe DpData*W
  ## ctrl; [Exp & W]
  -safe DpCtrl*W [DpCtrl*R,[LxSx|Amo.Safe]]
  ## addr; [Exp & M]; po; [Exp & W]
  -safe [DpAddr,[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]] [DpAddr,[LxSx|Amo.Safe]?,Po**W]
  ## addr; [Exp & M]; lrs; [Exp & R]
  -safe [DpAddr*R,[LxSx|Amo.Safe],PosWR,[LxSx|Amo.Safe]?] [DpAddr*W,PosWR,[LxSx|Amo.Safe]?]
  ## data; [Exp & M]; lrs; [Exp & R]
  -safe [DpData*W,PosWR,[LxSx|Amo.Safe]?]
  
  ### pob
  ## pick-addr-dep; [Exp & W]
  -safe DpAddrCsel*W [DpAddrCsel*R,[LxSx|Amo.Safe]]
  ## pick-data-dep
  -safe DpDataCsel*W
  ## pick-ctrl-dep; [Exp & W]
  -safe DpCtrlCsel*W [DpCtrlCsel*R,[LxSx|Amo.Safe]]
  ## pick-addr-dep; [Exp & M]; po; [Exp & W]
  -safe [DpAddrCsel,[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe]] [DpAddrCsel,[LxSx|Amo.Safe]?,Po**W]
  
  ### aob
  ## [Exp & M]; rmw; [Exp & M]
  -safe [LxSx|Amo.Safe]
  ## [Exp & M]; rmw; lrs; [A]
  -safe [[LxSx|Amo.Safe],PosWR,A,[LxSx|Amo.Safe]?]
  ## [Exp & M]; rmw; lrs; [Q]
  -safe [[LxSx|Amo.Safe],PosWR,Q,[LxSx|Amo.Safe]?]
  
  ### bob
  ## [Exp & M]; po; [dmb.full]; po; [Exp & M]
  -safe [[LxSx|Amo.Safe]?,DMB.SY***,[LxSx|Amo.Safe]?]
  ## [Exp & (R \ NoRet)]; po; [dmb.ld]; po; [Exp & M]
  -safe [DMB.LD*R*,[LxSx|Amo.Safe]?] [[LxSx|Amo.SafeNoReturn],DMB.LD*W*,[LxSx|Amo.Safe]?]
  ## [Exp & W]; po; [dmb.st]; po; [Exp & W]
  -safe [[LxSx|Amo.Safe]?,DMB.ST*WR,[LxSx|Amo.Safe]] [[LxSx|Amo.Safe]?,DMB.ST*WW]
  ## [range([A]; amo; [L])]; po; [Exp & M]
  -safe [A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?] [[LxSx|Amo.Safe]?,Po**R,A,Amo.Safe,L,Po*W*,[LxSx|Amo.Safe]?]
  ## [L]; po; [A]
  -safe [[LxSx|Amo.Safe]?,L,Po*WR,A,[LxSx|Amo.Safe]?]
  ## [A]; po; [Exp & M]
  -safe [A,Po*R*,[LxSx|Amo.Safe]?] [A,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?]
  ## [Q]; po; [Exp & M]
  -safe [Q,Po*R*,[LxSx|Amo.Safe]?] [Q,[LxSx|Amo.Safe],Po*W*,[LxSx|Amo.Safe]?]
  ## [Exp & M]; po; [L]
  -safe [[LxSx|Amo.Safe]?,Po**R,[LxSx|Amo.Safe],L] [[LxSx|Amo.Safe]?,Po**W,L]
  
  ### lwfs
  ## [Exp & M]; (po & same-loc); [Exp & W]
  -safe [[LxSx|Amo.Safe]?,Pos*R,[LxSx|Amo.Safe]] [[LxSx|Amo.Safe]?,Pos*W]
