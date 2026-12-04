  $ mcat2config7 --set-libdir ./libdir --conf --dump origin --let ca --let Exp-haz-ob --let haz-ob --let Exp-obs --let DSB-ob --let IFB-ob --let dob --let pob --let aob --let bob --let lwfs libdir/aarch64.cat
  ### ca
  ## fr
  -safe Fri Fre
  ## co
  -safe Coi Coe
  
  ### Exp-haz-ob
  ## [Exp & R]; (po & same-loc); [Exp & R]; (ca & ext); [Exp & W]
  -safe [PosRR,Fre] [PosRR,Coe]
  
  ### haz-ob
  ## Exp-haz-ob
  -safe [PosRR,Fre] [PosRR,Coe]
  
  ### Exp-obs
  ## [Exp & M]; (rf & ext); [Exp & M]
  -safe Rfe
  ## [Exp & M]; (ca & ext); [Exp & M]
  -safe Fre Coe
  
  ### DSB-ob
  ## [M]; po; [dsb.full]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe DSB.SYsWW DSB.SYsWR DSB.SYsRW DSB.SYsRR DSB.SYdWW DSB.SYdWR DSB.SYdRW DSB.SYdRR
  ## [(Exp & R) \ NoRet]; po; [dsb.ld]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe DSB.LDsRW DSB.LDsRR DSB.LDdRW DSB.LDdRR
  ## [Exp & W]; po; [dsb.st]; po; [~((Imp & (TTD & M)) | (Imp & (Instr & R)))]
  -safe DSB.STsWW DSB.STsWR DSB.STdWW DSB.STdWR
  
  ### IFB-ob
  ## [Exp & R]; ctrl; [IFB]; po
  -safe [DpCtrlsW,ISB] [DpCtrlsR,ISB] [DpCtrldW,ISB] [DpCtrldR,ISB]
  ## [Exp & R]; pick-ctrl-dep; [IFB]; po
  -safe [DpCtrlCselsW,ISB] [DpCtrlCselsR,ISB] [DpCtrlCseldW,ISB] [DpCtrlCseldR,ISB]
  ## [Exp & R]; addr; [Exp & M]; po; [IFB]; po
  -safe [DpAddrsW,ISBsWW] [DpAddrsW,ISBsWR] [DpAddrsW,ISBsRW] [DpAddrsW,ISBsRR] [DpAddrsW,ISBdWW] [DpAddrsW,ISBdWR] [DpAddrsW,ISBdRW] [DpAddrsW,ISBdRR] [DpAddrsR,ISBsWW] [DpAddrsR,ISBsWR] [DpAddrsR,ISBsRW] [DpAddrsR,ISBsRR] [DpAddrsR,ISBdWW] [DpAddrsR,ISBdWR] [DpAddrsR,ISBdRW] [DpAddrsR,ISBdRR] [DpAddrdW,ISBsWW] [DpAddrdW,ISBsWR] [DpAddrdW,ISBsRW] [DpAddrdW,ISBsRR] [DpAddrdW,ISBdWW] [DpAddrdW,ISBdWR] [DpAddrdW,ISBdRW] [DpAddrdW,ISBdRR] [DpAddrdR,ISBsWW] [DpAddrdR,ISBsWR] [DpAddrdR,ISBsRW] [DpAddrdR,ISBsRR] [DpAddrdR,ISBdWW] [DpAddrdR,ISBdWR] [DpAddrdR,ISBdRW] [DpAddrdR,ISBdRR]
  ## [Exp & R]; pick-addr-dep; [Exp & M]; po; [IFB]; po
  -safe [DpAddrCselsW,ISBsWW] [DpAddrCselsW,ISBsWR] [DpAddrCselsW,ISBsRW] [DpAddrCselsW,ISBsRR] [DpAddrCselsW,ISBdWW] [DpAddrCselsW,ISBdWR] [DpAddrCselsW,ISBdRW] [DpAddrCselsW,ISBdRR] [DpAddrCselsR,ISBsWW] [DpAddrCselsR,ISBsWR] [DpAddrCselsR,ISBsRW] [DpAddrCselsR,ISBsRR] [DpAddrCselsR,ISBdWW] [DpAddrCselsR,ISBdWR] [DpAddrCselsR,ISBdRW] [DpAddrCselsR,ISBdRR] [DpAddrCseldW,ISBsWW] [DpAddrCseldW,ISBsWR] [DpAddrCseldW,ISBsRW] [DpAddrCseldW,ISBsRR] [DpAddrCseldW,ISBdWW] [DpAddrCseldW,ISBdWR] [DpAddrCseldW,ISBdRW] [DpAddrCseldW,ISBdRR] [DpAddrCseldR,ISBsWW] [DpAddrCseldR,ISBsWR] [DpAddrCseldR,ISBsRW] [DpAddrCseldR,ISBsRR] [DpAddrCseldR,ISBdWW] [DpAddrCseldR,ISBdWR] [DpAddrCseldR,ISBdRW] [DpAddrCseldR,ISBdRR]
  ## DSB-ob; [IFB]; po
  -safe [DSB.LDsRW,ISB] [DSB.LDsRR,ISB] [DSB.LDdRW,ISB] [DSB.LDdRR,ISB] [DSB.STsWW,ISB] [DSB.STsWR,ISB] [DSB.STdWW,ISB] [DSB.STdWR,ISB] [DSB.SYsWW,ISB] [DSB.SYsWR,ISB] [DSB.SYsRW,ISB] [DSB.SYsRR,ISB] [DSB.SYdWW,ISB] [DSB.SYdWR,ISB] [DSB.SYdRW,ISB] [DSB.SYdRR,ISB]
  
  ### dob
  ## addr
  -safe DpAddrsW DpAddrsR DpAddrdW DpAddrdR
  ## data
  -safe DpDatasW DpDatadW
  ## ctrl; [Exp & W]
  -safe DpCtrlsW DpCtrldW
  ## addr; [Exp & M]; po; [Exp & W]
  -safe [DpAddrsW,PosWW] [DpAddrsW,PosRW] [DpAddrsW,PodWW] [DpAddrsW,PodRW] [DpAddrsR,PosWW] [DpAddrsR,PosRW] [DpAddrsR,PodWW] [DpAddrsR,PodRW] [DpAddrdW,PosWW] [DpAddrdW,PosRW] [DpAddrdW,PodWW] [DpAddrdW,PodRW] [DpAddrdR,PosWW] [DpAddrdR,PosRW] [DpAddrdR,PodWW] [DpAddrdR,PodRW]
  ## addr; [Exp & M]; lrs; [Exp & R]
  -safe [DpAddrsW,PosWR] [DpAddrdW,PosWR]
  ## data; [Exp & M]; lrs; [Exp & R]
  -safe [DpDatasW,PosWR] [DpDatadW,PosWR]
  
  ### pob
  ## pick-addr-dep; [Exp & W]
  -safe DpAddrCselsW DpAddrCseldW
  ## pick-data-dep
  -safe DpDataCselsW DpDataCseldW
  ## pick-ctrl-dep; [Exp & W]
  -safe DpCtrlCselsW DpCtrlCseldW
  ## pick-addr-dep; [Exp & M]; po; [Exp & W]
  -safe [DpAddrCselsW,PosWW] [DpAddrCselsW,PosRW] [DpAddrCselsW,PodWW] [DpAddrCselsW,PodRW] [DpAddrCselsR,PosWW] [DpAddrCselsR,PosRW] [DpAddrCselsR,PodWW] [DpAddrCselsR,PodRW] [DpAddrCseldW,PosWW] [DpAddrCseldW,PosRW] [DpAddrCseldW,PodWW] [DpAddrCseldW,PodRW] [DpAddrCseldR,PosWW] [DpAddrCseldR,PosRW] [DpAddrCseldR,PodWW] [DpAddrCseldR,PodRW]
  
  ### aob
  ## [Exp & M]; rmw; [Exp & M]
  -safe LxSx Amo.Swp Amo.Cas Amo.LdAdd Amo.StAdd
  ## [Exp & M]; rmw; lrs; [A]
  -safe [LxSx,PosWR,A] [Amo.Swp,PosWR,A] [Amo.Cas,PosWR,A] [Amo.LdAdd,PosWR,A] [Amo.StAdd,PosWR,A]
  ## [Exp & M]; rmw; lrs; [Q]
  -safe [LxSx,PosWR,Q] [Amo.Swp,PosWR,Q] [Amo.Cas,PosWR,Q] [Amo.LdAdd,PosWR,Q] [Amo.StAdd,PosWR,Q]
  
  ### bob
  ## [Exp & M]; po; [dmb.full]; po; [Exp & M]
  -safe DMB.SYsWW DMB.SYsWR DMB.SYsRW DMB.SYsRR DMB.SYdWW DMB.SYdWR DMB.SYdRW DMB.SYdRR
  ## [Exp & (R \ NoRet)]; po; [dmb.ld]; po; [Exp & M]
  -safe DMB.LDsRW DMB.LDsRR DMB.LDdRW DMB.LDdRR
  ## [Exp & W]; po; [dmb.st]; po; [Exp & W]
  -safe DMB.STsWW DMB.STdWW
  ## [range([A]; amo; [L])]; po; [Exp & M]
  -safe [A,Amo.Swp,L,PosWW] [A,Amo.Swp,L,PosWR] [A,Amo.Swp,L,PodWW] [A,Amo.Swp,L,PodWR] [A,Amo.Cas,L,PosWW] [A,Amo.Cas,L,PosWR] [A,Amo.Cas,L,PodWW] [A,Amo.Cas,L,PodWR] [A,Amo.LdAdd,L,PosWW] [A,Amo.LdAdd,L,PosWR] [A,Amo.LdAdd,L,PodWW] [A,Amo.LdAdd,L,PodWR] [A,Amo.StAdd,L,PosWW] [A,Amo.StAdd,L,PosWR] [A,Amo.StAdd,L,PodWW] [A,Amo.StAdd,L,PodWR] [PosWR,A,Amo.Swp,L,PosWW] [PosWR,A,Amo.Swp,L,PosWR] [PosWR,A,Amo.Swp,L,PodWW] [PosWR,A,Amo.Swp,L,PodWR] [PosWR,A,Amo.Cas,L,PosWW] [PosWR,A,Amo.Cas,L,PosWR] [PosWR,A,Amo.Cas,L,PodWW] [PosWR,A,Amo.Cas,L,PodWR] [PosWR,A,Amo.LdAdd,L,PosWW] [PosWR,A,Amo.LdAdd,L,PosWR] [PosWR,A,Amo.LdAdd,L,PodWW] [PosWR,A,Amo.LdAdd,L,PodWR] [PosWR,A,Amo.StAdd,L,PosWW] [PosWR,A,Amo.StAdd,L,PosWR] [PosWR,A,Amo.StAdd,L,PodWW] [PosWR,A,Amo.StAdd,L,PodWR] [PosRR,A,Amo.Swp,L,PosWW] [PosRR,A,Amo.Swp,L,PosWR] [PosRR,A,Amo.Swp,L,PodWW] [PosRR,A,Amo.Swp,L,PodWR] [PosRR,A,Amo.Cas,L,PosWW] [PosRR,A,Amo.Cas,L,PosWR] [PosRR,A,Amo.Cas,L,PodWW] [PosRR,A,Amo.Cas,L,PodWR] [PosRR,A,Amo.LdAdd,L,PosWW] [PosRR,A,Amo.LdAdd,L,PosWR] [PosRR,A,Amo.LdAdd,L,PodWW] [PosRR,A,Amo.LdAdd,L,PodWR] [PosRR,A,Amo.StAdd,L,PosWW] [PosRR,A,Amo.StAdd,L,PosWR] [PosRR,A,Amo.StAdd,L,PodWW] [PosRR,A,Amo.StAdd,L,PodWR] [PodWR,A,Amo.Swp,L,PosWW] [PodWR,A,Amo.Swp,L,PosWR] [PodWR,A,Amo.Swp,L,PodWW] [PodWR,A,Amo.Swp,L,PodWR] [PodWR,A,Amo.Cas,L,PosWW] [PodWR,A,Amo.Cas,L,PosWR] [PodWR,A,Amo.Cas,L,PodWW] [PodWR,A,Amo.Cas,L,PodWR] [PodWR,A,Amo.LdAdd,L,PosWW] [PodWR,A,Amo.LdAdd,L,PosWR] [PodWR,A,Amo.LdAdd,L,PodWW] [PodWR,A,Amo.LdAdd,L,PodWR] [PodWR,A,Amo.StAdd,L,PosWW] [PodWR,A,Amo.StAdd,L,PosWR] [PodWR,A,Amo.StAdd,L,PodWW] [PodWR,A,Amo.StAdd,L,PodWR] [PodRR,A,Amo.Swp,L,PosWW] [PodRR,A,Amo.Swp,L,PosWR] [PodRR,A,Amo.Swp,L,PodWW] [PodRR,A,Amo.Swp,L,PodWR] [PodRR,A,Amo.Cas,L,PosWW] [PodRR,A,Amo.Cas,L,PosWR] [PodRR,A,Amo.Cas,L,PodWW] [PodRR,A,Amo.Cas,L,PodWR] [PodRR,A,Amo.LdAdd,L,PosWW] [PodRR,A,Amo.LdAdd,L,PosWR] [PodRR,A,Amo.LdAdd,L,PodWW] [PodRR,A,Amo.LdAdd,L,PodWR] [PodRR,A,Amo.StAdd,L,PosWW] [PodRR,A,Amo.StAdd,L,PosWR] [PodRR,A,Amo.StAdd,L,PodWW] [PodRR,A,Amo.StAdd,L,PodWR]
  ## [L]; po; [A]
  -safe [L,PosWR,A] [L,PodWR,A]
  ## [A]; po; [Exp & M]
  -safe [A,PosRW] [A,PosRR] [A,PodRW] [A,PodRR]
  ## [Q]; po; [Exp & M]
  -safe [Q,PosRW] [Q,PosRR] [Q,PodRW] [Q,PodRR]
  ## [Exp & M]; po; [L]
  -safe [PosWW,L] [PosRW,L] [PodWW,L] [PodRW,L]
  
  ### lwfs
  ## [Exp & M]; (po & same-loc); [Exp & W]
  -safe PosWW PosRW
