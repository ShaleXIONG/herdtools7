  $ mcat2config7 --set-libdir ./libdir --conf --dump origin --let ca --let Exp-haz-ob --let haz-ob --let Exp-obs --let DSB-ob --let IFB-ob --let dob --let pob --let aob --let bob --let lwfs libdir/aarch64.cat
  ### ca
  ## fr
  -safe [Fri|Fre]
  ## co
  -safe [Coi|Coe]
  
  ### Exp-haz-ob
  ## [Exp & R]; (po & same-loc); [Exp & R]; (ca & ext); [Exp & W]
  -safe [PosRR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]]
  
  ### haz-ob
  ## Exp-haz-ob
  -safe [PosRR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]]
  
  ### Exp-obs
  ## [Exp & M]; (rf & ext); [Exp & M]
  -safe Rfe
  ## [Exp & M]; (ca & ext); [Exp & M]
  -safe [Fre|Coe]
  
  ### DSB-ob
  ## [M]; po; [dsb.full]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [(Exp & R) \ NoRet]; po; [dsb.ld]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe [[DSB.LDsRW|DSB.LDsRR|DSB.LDdRW|DSB.LDdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd],[DSB.LDsWW|DSB.LDsWR|DSB.LDdWW|DSB.LDdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & W]; po; [dsb.st]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  
  ### IFB-ob
  ## [Exp & R]; ctrl; [IFB]; po
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpCtrlsW|DpCtrlsR|DpCtrldW|DpCtrldR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & R]; pick-ctrl-dep; [IFB]; po
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpCtrlCselsW|DpCtrlCselsR|DpCtrlCseldW|DpCtrlCseldR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & R]; addr; [Exp & M]; po; [IFB]; po
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[ISBsWW|ISBsWR|ISBsRW|ISBsRR|ISBdWW|ISBdWR|ISBdRW|ISBdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & R]; pick-addr-dep; [Exp & M]; po; [IFB]; po
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpAddrCselsW|DpAddrCselsR|DpAddrCseldW|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[ISBsWW|ISBsWR|ISBsRW|ISBsRR|ISBdWW|ISBdWR|ISBdRW|ISBdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## DSB-ob; [IFB]; po
  -safe [[DSB.LDsRW|DSB.LDsRR|DSB.LDdRW|DSB.LDdRR|DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR|DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd],[DSB.LDsWW|DSB.LDsWR|DSB.LDdWW|DSB.LDdWR|DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR|DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [Amo.StAdd,[DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR|DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  
  ### dob
  ## addr
  -safe [DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR]
  ## data
  -safe [DpDatasW|DpDatadW]
  ## ctrl; [Exp & W]
  -safe [DpCtrlsW|DpCtrldW] [[DpCtrlsR|DpCtrldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  ## addr; [Exp & M]; po; [Exp & W]
  -safe [[DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW|PodWW|PodRW]] [[DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR|PodWR|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  ## addr; [Exp & M]; lrs; [Exp & R]
  -safe [[DpAddrsW|DpAddrdW],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [[DpAddrsR|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## data; [Exp & M]; lrs; [Exp & R]
  -safe [[DpDatasW|DpDatadW],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  
  ### pob
  ## pick-addr-dep; [Exp & W]
  -safe [DpAddrCselsW|DpAddrCseldW] [[DpAddrCselsR|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  ## pick-data-dep
  -safe [DpDataCselsW|DpDataCseldW]
  ## pick-ctrl-dep; [Exp & W]
  -safe [DpCtrlCselsW|DpCtrlCseldW] [[DpCtrlCselsR|DpCtrlCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  ## pick-addr-dep; [Exp & M]; po; [Exp & W]
  -safe [[DpAddrCselsW|DpAddrCselsR|DpAddrCseldW|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW|PodWW|PodRW]] [[DpAddrCselsW|DpAddrCselsR|DpAddrCseldW|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR|PodWR|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  
  ### aob
  ## [Exp & M]; rmw; [Exp & M]
  -safe [LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]
  ## [Exp & M]; rmw; lrs; [A]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,A,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & M]; rmw; lrs; [Q]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,Q,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  
  ### bob
  ## [Exp & M]; po; [dmb.full]; po; [Exp & M]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DMB.SYsWW|DMB.SYsWR|DMB.SYsRW|DMB.SYsRR|DMB.SYdWW|DMB.SYdWR|DMB.SYdRW|DMB.SYdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & (R \ NoRet)]; po; [dmb.ld]; po; [Exp & M]
  -safe [[DMB.LDsRW|DMB.LDsRR|DMB.LDdRW|DMB.LDdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd],[DMB.LDsWW|DMB.LDsWR|DMB.LDdWW|DMB.LDdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & W]; po; [dmb.st]; po; [Exp & W]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DMB.STsWW|DMB.STdWW]] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DMB.STsWR|DMB.STdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  ## [range([A]; amo; [L])]; po; [Exp & M]
  -safe [[PosWR|PosRR|PodWR|PodRR]?,A,[Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],L,[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],[PosWR|PosRR|PodWR|PodRR],A,[Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],L,[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [L]; po; [A]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,L,[PosWR|PodWR],A,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [A]; po; [Exp & M]
  -safe [A,[PosRW|PosRR|PodRW|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [A,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Q]; po; [Exp & M]
  -safe [Q,[PosRW|PosRR|PodRW|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?] [Q,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  ## [Exp & M]; po; [L]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW|PodWW|PodRW],L] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR|PodWR|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],L]
  
  ### lwfs
  ## [Exp & M]; (po & same-loc); [Exp & W]
  -safe [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW]] [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
