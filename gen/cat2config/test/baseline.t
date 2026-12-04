aarch64.cat
  $ mcat2config7 --set-libdir ./libdir --let ca libdir/aarch64.cat
  [Fri|Fre]
  [Coi|Coe]
  $ mcat2config7 --set-libdir ./libdir --let lrs libdir/aarch64.cat
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  $ mcat2config7 --set-libdir ./libdir --let Exp-haz-ob libdir/aarch64.cat
  [PosRR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]]
  $ mcat2config7 --set-libdir ./libdir --let haz-ob libdir/aarch64.cat
  [PosRR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[Fre|Coe]]
  $ mcat2config7 --set-libdir ./libdir --let Exp-obs libdir/aarch64.cat
  Rfe
  [Fre|Coe]
aarch64hwreqs.cat
  $ mcat2config7 --set-libdir ./libdir --let DSB-ob libdir/aarch64.cat
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[DSB.LDsRW|DSB.LDsRR|DSB.LDdRW|DSB.LDdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd],[DSB.LDsWW|DSB.LDsWR|DSB.LDdWW|DSB.LDdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  $ mcat2config7 --set-libdir ./libdir --let IFB-ob libdir/aarch64.cat
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpCtrlsW|DpCtrlsR|DpCtrldW|DpCtrldR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpCtrlCselsW|DpCtrlCselsR|DpCtrlCseldW|DpCtrlCseldR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[ISBsWW|ISBsWR|ISBsRW|ISBsRR|ISBdWW|ISBdWR|ISBdRW|ISBdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DpAddrCselsW|DpAddrCselsR|DpAddrCseldW|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[ISBsWW|ISBsWR|ISBsRW|ISBsRR|ISBdWW|ISBdWR|ISBdRW|ISBdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[DSB.LDsRW|DSB.LDsRR|DSB.LDdRW|DSB.LDdRR|DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR|DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd],[DSB.LDsWW|DSB.LDsWR|DSB.LDdWW|DSB.LDdWR|DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR|DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [Amo.StAdd,[DSB.STsWW|DSB.STsWR|DSB.STdWW|DSB.STdWR|DSB.SYsWW|DSB.SYsWR|DSB.SYsRW|DSB.SYsRR|DSB.SYdWW|DSB.SYdWR|DSB.SYdRW|DSB.SYdRR],ISB,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  $ mcat2config7 --set-libdir ./libdir --let dob libdir/aarch64.cat
  [DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR]
  [DpDatasW|DpDatadW]
  [DpCtrlsW|DpCtrldW]
  [[DpCtrlsR|DpCtrldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  [[DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW|PodWW|PodRW]]
  [[DpAddrsW|DpAddrsR|DpAddrdW|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR|PodWR|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  [[DpAddrsW|DpAddrdW],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[DpAddrsR|DpAddrdR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[DpDatasW|DpDatadW],PosWR,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  $ mcat2config7 --set-libdir ./libdir --let pob libdir/aarch64.cat
  [DpAddrCselsW|DpAddrCseldW]
  [[DpAddrCselsR|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  [DpDataCselsW|DpDataCseldW]
  [DpCtrlCselsW|DpCtrlCseldW]
  [[DpCtrlCselsR|DpCtrlCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  [[DpAddrCselsW|DpAddrCselsR|DpAddrCseldW|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW|PodWW|PodRW]]
  [[DpAddrCselsW|DpAddrCselsR|DpAddrCseldW|DpAddrCseldR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR|PodWR|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  $ mcat2config7 --set-libdir ./libdir --let aob libdir/aarch64.cat
  [LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,A,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],PosWR,Q,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  $ mcat2config7 --set-libdir ./libdir --let bob libdir/aarch64.cat
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DMB.SYsWW|DMB.SYsWR|DMB.SYsRW|DMB.SYsRR|DMB.SYdWW|DMB.SYdWR|DMB.SYdRW|DMB.SYdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[DMB.LDsRW|DMB.LDsRR|DMB.LDdRW|DMB.LDdRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd],[DMB.LDsWW|DMB.LDsWR|DMB.LDdWW|DMB.LDdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DMB.STsWW|DMB.STdWW]]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[DMB.STsWR|DMB.STdWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
  [[PosWR|PosRR|PodWR|PodRR]?,A,[Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],L,[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],[PosWR|PosRR|PodWR|PodRR],A,[Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],L,[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,L,[PosWR|PodWR],A,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [A,[PosRW|PosRR|PodRW|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [A,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [Q,[PosRW|PosRR|PodRW|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [Q,[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],[PosWW|PosWR|PodWW|PodWR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW|PodWW|PodRW],L]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR|PodWR|PodRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd],L]
aarch64deps.cat
  $ mcat2config7 --set-libdir ./libdir --let lwfs libdir/aarch64.cat
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWW|PosRW]]
  [[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]?,[PosWR|PosRR],[LxSx|Amo.Swp|Amo.Cas|Amo.LdAdd|Amo.StAdd]]
Pure unions (temporarily disabled as their output is very large)
$ mcat2config7 --set-libdir ./libdir --let pick-lob libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let hw-reqs libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let obs libdir/aarch64.cat
Recursive unions (temporarily disabled as their output is very large)
$ mcat2config7 --set-libdir ./libdir --let ob libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let lob libdir/aarch64.cat
$ mcat2config7 --set-libdir ./libdir --let local-hw-reqs libdir/aarch64.cat
