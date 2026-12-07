!==========================================!
!   Provide the shared library interface   !
!==========================================!
! BASE $Id$

  !     This is a collection of routines that provide an interface to
  !     the shared library version of FVS. Other routines that exist
  !     inside FVS may also be called.

  !     Created in late 2011 by Nick Crookston, RMRS-Moscow
  !     In 2019 additional interface routines were added to allow for C functions
  !     that are part of the API to call fortran functions with character strings.
  !     The fortran routines that can be called by C have an upper case C added to
  !     the routine name. See apisubs.c for the C functions that are used to call
  !     the fortran routines.

subroutine fvsDimSizes(ntrees,ncycles,nplots,maxtrees,maxspecies, &
     & maxplots,maxcycles)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXPLT, CFG_MAXTRE
  use PLOT_MOD, only: IPTINV
  use CONTRL_MOD, only: LSTART, IREC1, ITRN, NCYC
  implicit none
  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSDIMSIZES'::FVSDIMSIZES
!DEC$ ATTRIBUTES REFERENCE :: NTREES, NCYCLES, NPLOTS, MAXTREES
!DEC$ ATTRIBUTES REFERENCE :: MAXSPECIES, MAXPLOTS, MAXCYCLES

  ! Variables
  integer :: ntrees,ncycles,nplots,maxtrees,maxspecies,maxplots,maxcycles
  if (.not.VARIANT_SELECTED()) then
     ntrees = -FVS_NO_VARIANT
     ncycles = -FVS_NO_VARIANT
     nplots = -FVS_NO_VARIANT
     maxtrees = -FVS_NO_VARIANT
     maxspecies = -FVS_NO_VARIANT
     maxplots = -FVS_NO_VARIANT
     maxcycles = -FVS_NO_VARIANT
     return
  end if

  if (LSTART) then
     ntrees = IREC1
  else
     ntrees = ITRN
  end if
  ncycles = NCYC
  nplots = IPTINV
  maxtrees = CFG_MAXTRE
  maxspecies = CFG_MAXSP
  maxplots = CFG_MAXPLT
  maxcycles = MAXCYC
  return
end subroutine fvsDimSizes

subroutine fvsSummary(summary,icycle,ncycles,maxrow,maxcol, &
     & rtnCode)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use OUTCOM_MOD, only: IOSUM
  use CONTRL_MOD, only: NCYC
  implicit none

  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSSUMMARY'::FVSSUMMARY
!DEC$ ATTRIBUTES REFERENCE :: SUMMARY, ICYCLE, NCYCLES, MAXROW
!DEC$ ATTRIBUTES REFERENCE :: MAXCOL, RTNCODE

  ! Variables
  integer :: summary(22),icycle,ncycles,maxrow,maxcol,rtnCode

  if (.not.VARIANT_SELECTED()) then
     rtnCode = FVS_NO_VARIANT
     return
  end if

  maxrow = maxcy1
  maxcol = 22
  ncycles = ncyc
  if (icycle <= 0 .or. icycle > ncyc+1) then
     rtnCode = 1
  else
     summary = iosum(:maxcol,icycle)
     rtnCode = 0
  end if
  return
end subroutine fvsSummary

#ifdef CMPgcc
subroutine fvsTreeAttrC(namei,nch,actioni,ntrees,attr,rtnCode) &
     & bind(c, name = "fvsTreeAttrC")
  use APISUBS_MOD, only: fvsTreeAttr
  use iso_c_binding
  implicit none

  !     C-callable version of fvsTreeAttr where namei and actioni are
  !     C-bindings of their correspoinding arguments.

  ! Variables
  integer(c_int),bind(c) :: nch,rtnCode,ntrees
  real(c_double),dimension(ntrees),bind(c) :: attr
  character(c_char),dimension(10),bind(c) :: namei,actioni
  character(len=10) :: name
  character(len=4) :: action
  integer :: i

  if (nch == 0 .or. nch > 10) then
     rtnCode = 4
     return
  end if
  name = " "
  do i = 1,nch
     name(i:i) = namei(i)
  end do
  action = "get"
  if (actioni(1) == "s") action = "set"
  call fvsTreeAttr(name,nch,action,ntrees,attr,rtnCode)
  return
end subroutine fvsTreeAttrC
#endif

subroutine fvsTreeAttr(name,nch,action,ntrees,attr,rtnCode)
  use APISUBS_MOD, only: fvsTreeAttr_CHECKED => fvsTreeAttr
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSTREEATTR'::FVSTREEATTR
!DEC$ ATTRIBUTES REFERENCE :: NAME, NCH, ACTION, NTREES, ATTR, RTNCODE

  ! Variables
  integer :: nch,ntrees,rtnCode
  real(kind = 8)      :: attr(ntrees)
  character(len=10) :: name
  character(len=4)  :: action

  call fvsTreeAttr_CHECKED(name,nch,action,ntrees,attr,rtnCode)
end subroutine fvsTreeAttr

#ifdef CMPgcc
subroutine fvsSpeciesAttrC(namei,nch,actioni,attr,rtnCode) &
     & bind(c, name = "fvsSpeciesAttrC")
  use APISUBS_MOD, only: fvsSpeciesAttr
  use iso_c_binding
  use VARCFG_MOD, only: CFG_MAXSP
  implicit none

  !     C-callable version of fvsSpeciesAttr where namei and actioni are
  !     C-bindings of their correspoinding arguments.

  ! Common blocks
  include "PRGPRM.f90"

  ! Variables
  integer(c_int),bind(c) :: nch,rtnCode
  real(c_double),dimension(CFG_MAXSP),bind(c) :: attr
  character(c_char),dimension(10),bind(c) :: namei,actioni
  character(len=10) :: name
  character(len=4) :: action
  integer :: i

  if (nch == 0 .or. nch > 10) then
     rtnCode = 4
     return
  end if
  name = " "
  do i = 1,nch
     name(i:i) = namei(i)
  end do
  action = "get"
  if (actioni(1) == "s") action = "set"
  call fvsSpeciesAttr(name,nch,action,attr,rtnCode)
  return
end subroutine fvsSpeciesAttrC
#endif

subroutine fvsSpeciesAttr(name,nch,action,attr,rtnCode)
  use APISUBS_MOD, only: fvsSpeciesAttr_CHECKED => fvsSpeciesAttr
  use VARCFG_MOD, only: CFG_MAXSP
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE:: FVSSPECIESATTR
!DEC$ ATTRIBUTES ALIAS:'FVSSPECIESATTR'::FVSSPECIESATTR
!DEC$ ATTRIBUTES REFERENCE :: NAME, NCH, ACTION, ATTR, RTNCODE

  ! Variables
  integer :: nch,rtnCode
  real(kind = 8)      :: attr(CFG_MAXSP)
  character(len=10) :: name
  character(len=4)  :: action

  call fvsSpeciesAttr_CHECKED(name,nch,action,attr,rtnCode)
end subroutine fvsSpeciesAttr

#ifdef CMPgcc
subroutine fvsEvmonAttrC(namei,nch,actioni,attr,rtnCode) &
     & bind(c, name = "fvsEvmonAttrC")
  use APISUBS_MOD, only: fvsEvmonAttr
  use iso_c_binding
  implicit none

  !     C-callable version of fvsSpeciesAttr where namei and actioni are
  !     C-bindings of their correspoinding arguments.

  ! Variables
  integer(c_int),bind(c) :: nch,rtnCode
  real(c_double),bind(c) :: attr
  character(c_char),dimension(9),bind(c) :: namei,actioni
  character(len=9) :: name
  character(len=4) :: action
  integer :: i

  if (nch == 0 .or. nch > 9) then
     rtnCode = 4
     return
  end if
  name = " "
  do i = 1,nch
     name(i:i) = namei(i)
  end do
  action = "get"
  if (actioni(1) == "s") action = "set"
  call fvsEvmonAttr(name,nch,action,attr,rtnCode)
  return
end subroutine fvsEvmonAttrC
#endif

subroutine fvsEvmonAttr(name,nch,action,attr,rtnCode)
  use APISUBS_MOD, only: fvsEvmonAttr_CHECKED => fvsEvmonAttr
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSEVMONATTR'::FVSEVMONATTR
!DEC$ ATTRIBUTES REFERENCE :: NAME, NCH, ACTION, ATTR, RTNCODE

  ! Variables
  integer :: nch,rtnCode
  real(kind = 8)      :: attr
  character(len=9) :: name
  character(len=4)  :: action

  call fvsEvmonAttr_CHECKED(name,nch,action,attr,rtnCode)
end subroutine fvsEvmonAttr

subroutine fvsAddTrees(in_dbh,in_species,in_ht,in_cratio, &
     & in_plot,in_tpa,ntrees,rtnCode)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use RDPSRT_MOD, only: RDPSRT
  use VARCFG_MOD, only: CFG_MAXTRE
  use CWCALC_MOD, only: CWCALC
  use EXMIST_MOD, only: MISPUTZ
  use SPESRT_MOD, only: SPESRT
  use ESTREE_MOD, only: IESTAT
  use STDSTK_MOD, only: NBFDEF, NCFDEF, PDBH, PHT, PMRBFV, PMRCFV, PTOCFV
  use VARCOM_MOD, only: PTBALT
  use ARRAYS_MOD, only: ABIRTH, BFV, CFV, CRWDTH, DBH, DEFECT, DG, HT, HTG, ICR, IDTREE, IMC, &
       &IND, ISP, ISPECL, ITRE, ITRUNC, NORMHT, OLDPCT, OLDRN, PCT, PROB, WK1, WK2, WK4, ZRAND, &
       &MCFV, SCFV, CULL, DECAYCD, WDLDSTEM, ABVGRD_BIO, MERCH_BIO, CUBSAW_BIO, ABVGRD_CARB, &
       &MERCH_CARB, CUBSAW_CARB, CARB_FRAC, FOLI_BIO, FOLI_CARB
  use CONTRL_MOD, only: ICYC, IFST, IREC1, ITRN, JOSTND
  implicit none

  !     rtnCode = 0 when all is OK
  !               1 when there is no room for the ntrees
  !                 or when ntrees is zero

  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSADDTREES'::FVSADDTREES
!DEC$ ATTRIBUTES REFERENCE :: IN_DBH, IN_SPECIES, IN_HT, IN_CRATIO
!DEC$ ATTRIBUTES REFERENCE :: IN_PLOT, IN_TPA, NTREES, RTNCODE

  ! Variables
  real(kind = 8) :: in_dbh(ntrees),in_species(ntrees),in_ht(ntrees),in_cratio(ntrees),in_plot(ntrees), &
       & in_tpa(ntrees)
  real :: cw,crdum
  integer :: ntrees,rtnCode,i

  if (.not.VARIANT_SELECTED()) then
     rtnCode = FVS_NO_VARIANT
     return
  end if

  rtnCode = 0
  if (ntrees == 0 .or. ntrees+itrn > CFG_MAXTRE) then
     rtnCode = 1
     return
  end if

  do i = 1,ntrees
     itrn = itrn+1
     dbh(itrn) = real (in_dbh    (i),4)
     isp(itrn) = int  (in_species(i),4)
     ht (itrn) = real (in_ht     (i),4)
     icr(itrn) = int  (in_cratio (i),4)
     itre(itrn) = int  (in_plot   (i),4)
     prob(itrn) = real (in_tpa    (i),4)
     imc(itrn) = 2
     cfv(itrn) = 0.0
     itrunc(itrn) = 0
     normht(itrn) = 0
     crdum = icr(itrn)
     call cwcalc(isp(itrn),prob(itrn),dbh(itrn),ht(itrn),crdum, &
          & icr(itrn),cw,0,jostnd)
     crwdth(itrn) = cw

     dg(itrn) = 0.0
     htg(itrn) = 0.0
     pct(itrn) = 0.0
     oldpct(itrn) = 0.0
     wk1(itrn) = 0.0
     wk2(itrn) = 0.
     wk4(itrn) = 0.
     mcfv(itrn) = 0.
     scfv(itrn) = 0.
     bfv(itrn) = 0.0
     cull(itrn) = 0.
     decaycd(itrn) = 0
     wdldstem(itrn) = 0
     abvgrd_bio(itrn) = 0.
     merch_bio(itrn) = 0.
     cubsaw_bio(itrn) = 0.
     foli_bio(itrn) = 0.
     abvgrd_carb(itrn) = 0.
     merch_carb(itrn) = 0.
     cubsaw_carb(itrn) = 0.
     foli_carb(itrn) = 0.
     carb_frac(itrn) = 0.
     iestat(itrn) = 0
     ptbalt(itrn) = 0.
     idtree(itrn) = 10000000+icyc*10000+itrn
     call misputz(itrn,0)

     abirth(itrn) = 5
     defect(itrn) = 0
     ispecl(itrn) = 0
     oldrn(itrn) = 0.
     ptocfv(itrn) = 0.
     pmrcfv(itrn) = 0.
     pmrbfv(itrn) = 0.
     ncfdef(itrn) = 0
     nbfdef(itrn) = 0
     pdbh(itrn) = 0.
     pht(itrn) = 0.
     zrand(itrn) = -999.
  end do

  !     set the value of irec1 to point to the last location in the
  !     treelist. call spesrt to reestablish the species order sort.

  irec1 = itrn
  call spesrt

  !     reestablish the diameter sort (include the new trees).

  call rdpsrt (itrn,dbh,ind,.true.)

  !     set ifst=1 so that the sample tree records will be repicked
  !     next time dist is called.

  ifst = 1
  return
end subroutine fvsAddTrees

subroutine fvsSpeciesCode(fvs_code,fia_code,plant_code, &
     & indx,nchfvs,nchfia,nchplant,rtnCode)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use VARCFG_MOD, only: CFG_MAXSP
  use PLOT_MOD, only: FIAJSP, JSP, PLNJSP
  implicit none

  !     rtnCode = 0 when all is OK
  !               1 when index is out of bounds
  !     indx    = species index

  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,ALIAS:'FVSSPECIESCODE'::FVSSPECIESCODE
!DEC$ ATTRIBUTES C,DECORATE :: FVSSPECIESCODE
!DEC$ ATTRIBUTES REFERENCE :: FVS_CODE, FIA_CODE, PLANT_CODE, INDX
!DEC$ ATTRIBUTES REFERENCE :: NCHFVS, NCHFIA, NCHPLANT, RTNCODE

  ! Variables
  integer :: indx,nchfvs,nchfia,nchplant,rtnCode
  character(len=4) :: fvs_code
  character(len=4) :: fia_code
  character(len=6) :: plant_code

  if (.not.VARIANT_SELECTED()) then
     nchfvs = 0
     nchfia = 0
     nchplant = 0
     rtnCode = FVS_NO_VARIANT
     return
  end if

  if (indx == 0 .or. indx > CFG_MAXSP) then
     nchfvs = 0
     nchfia = 0
     nchplant = 0
     rtnCode = 1
  else
     fvs_code = JSP   (indx)
     fia_code = FIAJSP(indx)
     plant_code = PLNJSP(indx)
     nchfvs = len_trim(JSP   (indx))
     nchfia = len_trim(FIAJSP(indx))
     nchplant = len_trim(PLNJSP(indx))
     rtnCode = 0
  end if
  return
end subroutine fvsSpeciesCode

#ifdef CMPgcc
subroutine fvsSpeciesCodeC(fvs_code,fia_code,plant_code,indx) &
     & bind(c, name = "fvsSpeciesCodeC")
  use VARCFG_MOD, only: VARIANT_SELECTED
  use iso_c_binding
  use VARCFG_MOD, only: CFG_MAXSP
  use PLOT_MOD, only: FIAJSP, JSP, PLNJSP
  implicit none

  !     rtnCode = 0 when all is OK
  !               1 when index is out of bounds
  !     indx    = species index

  ! Common blocks
  include "PRGPRM.f90"

  ! Variables
  integer(c_int),bind(c) :: indx
  integer :: i,nch
  character(c_char),dimension(5),bind(c) :: fvs_code
  character(c_char),dimension(5),bind(c) :: fia_code
  character(c_char),dimension(7),bind(c) :: plant_code
  if (.not.VARIANT_SELECTED()) then
     fvs_code(1) = char(0)
     fia_code(1) = char(0)
     plant_code(1) = char(0)
     return
  end if

  if (indx == 0 .or. indx > CFG_MAXSP) then
     fvs_code(1) = char(0)
     fia_code(1) = char(0)
     plant_code(1) = char(0)
  else
     nch = len_trim(JSP(indx))
     do i = 1,nch
        fvs_code(i) = JSP(indx)(i:i)
     end do
     fvs_code(nch+1) = char(0)
     nch = len_trim(FIAJSP(indx))
     do i = 1,nch
        fia_code(i) = FIAJSP(indx)(i:i)
     end do
     fia_code(nch+1) = char(0)
     nch = len_trim(PLNJSP(indx))
     do i = 1,nch
        plant_code(i) = PLNJSP(indx)(i:i)
     end do
     plant_code(nch+1) = char(0)
  end if
  return
end subroutine fvsSpeciesCodeC
#endif

subroutine fvsCutTrees(pToCut,ntrees,rtnCode)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use VARCFG_MOD, only: CFG_MAXTRE

  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSCUTTREES'::FVSCUTTREES
!DEC$ ATTRIBUTES REFERENCE :: PTOCUT, NTREES, RTNCODE

  ! Variables
  integer :: ntrees,rtnCode
  double precision :: pToCut(ntrees)
  if (.not.VARIANT_SELECTED()) then
     rtnCode = FVS_NO_VARIANT
     return
  end if

  pToCut = 0.
  if (ntrees <= 0 .or. ntrees > CFG_MAXTRE) then
     rtnCode = 1
     return
  end if

  print *,"Not yet implemented"
  rtnCode = 1
  return
end subroutine fvsCutTrees

#ifdef CMPgcc
subroutine fvsStandIDC(sID,sCN,mID,mCase) &
     & bind(c, name = "fvsStandIDC")
  use VARCFG_MOD, only: VARIANT_SELECTED
  use iso_c_binding
  use DB_STATE_MOD, only: CASEID
  use PLOT_MOD, only: MGMID, NPLT, DBCN
  implicit none

  ! Common blocks
  include "PRGPRM.f90"

  ! Variables
  integer :: i,ncsID,ncCN,ncmID,ncCase
  character(c_char),dimension(len(NPLT  )+1),bind(c) :: sID
  character(c_char),dimension(len(DBCN  )+1),bind(c) :: sCN
  character(c_char),dimension(len(MGMID )+1),bind(c) :: mID
  character(c_char),dimension(len(CASEID)+1),bind(c) :: mCase

  if (.not.VARIANT_SELECTED()) then
     sID(1) = char(0)
     sCN(1) = char(0)
     mID(1) = char(0)
     mCase(1) = char(0)
     return
  end if

  ncsID = len_trim(NPLT)
  ncCN = len_trim(DBCN)
  ncmID = len_trim(MGMID)
  ncCase = len_trim(CASEID)
  do i = 1,ncsID
     sID(i) = NPLT(i:i)
  end do
  sID(ncsID+1) = char(0)
  do i = 1,ncCN
     sCN(i) = DBCN(i:i)
  end do
  sCN(ncCN+1) = char(0)
  do i = 1,ncmID
     mID(i) = MGMID(i:i)
  end do
  mID(ncmID+1) = char(0)
  do i = 1,ncCase
     mCase(i) = CASEID(i:i)
  end do
  mCase(ncCase+1) = char(0)
  return
end subroutine fvsStandIDC
#endif

subroutine fvsStandID(sID,sCN,mID,ncsID,ncCN,ncmID)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT

  ! Common blocks
  use PLOT_MOD, only: MGMID, NPLT, DBCN
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSSTANDID'::FVSSTANDID
!DEC$ ATTRIBUTES REFERENCE :: SID, SCN, MID, NCSID, NCCN, NCMID

  ! Variables
  integer :: ncsID,ncCN,ncmID

  character(len=len(NPLT)) :: sID
  character(len=len(DBCN)) :: sCN
  character(len=len(MGMID)) :: mID

  if (.not.VARIANT_SELECTED()) then
     sID = ' '
     sCN = ' '
     mID = ' '
     ncsID = -FVS_NO_VARIANT
     ncCN = -FVS_NO_VARIANT
     ncmID = -FVS_NO_VARIANT
     return
  end if

  sID = trim(NPLT)
  sCN = trim(DBCN)
  mID = trim(MGMID)
  ncsID = len_trim(NPLT)
  ncCN = len_trim(DBCN)
  ncmID = len_trim(MGMID)
  return
end subroutine fvsStandID

#ifdef CMPgcc
subroutine fvsCloseFileC(filenamei,nch) &
     & bind(c, name = "fvsCloseFileC")
  use APISUBS_MOD, only: fvsCloseFile
  use iso_c_binding
  implicit none

  ! Variables
  integer(c_int),bind(c) :: nch
  integer :: i
  character(c_char),dimension(nch),bind(c) :: filenamei
  character(len=255) :: filename

  do i = 1,nch
     filename(i:i) = filenamei(i)
  end do
  call fvsCloseFile(filename,nch)
  return
end subroutine fvsCloseFileC
#endif

subroutine fvsCloseFile(filename,nch)
  use APISUBS_MOD, only: fvsCloseFile_CHECKED => fvsCloseFile
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'FVSCLOSEFILE'::FVSCLOSEFILE
!DEC$ ATTRIBUTES REFERENCE :: FILENAME, NCH

  ! Variables
  integer :: nch
  character(len=nch) :: filename

  call fvsCloseFile_CHECKED(filename,nch)
end subroutine fvsCloseFile

subroutine fvsAddActivity(idt,iactk,inprms,nprms,rtnCode)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use OPADD_MOD, only: OPADD, OPINCR
  use OPKEY_MOD, only: OPKEY
  use CONTRL_MOD, only: ICYC, NCYC, IY
  implicit none

  !     add an activity to the schedule.

  !     rtnCode = 0: added
  !             = 1: not added; activity arrays full or idt <= 0
  !             = 2: not added; idt is before the current cycle (in cycle
  !                  1, before the inventory year) or at/after the end
  !                  of the projection
  !             = 3: not added; no stand in progress (add at stop point 7
  !                  or later)
  !             = 4: not added; iactk is not a recognized activity code
  !                  that can be scheduled through the API

  !     an activity dated in the current cycle runs only if its step has
  !     not already run in this cycle. cutting activities (THIN* and the
  !     others done by CUTS) for the current cycle must be added at stop
  !     point 1 or 2.

  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,ALIAS:'FVSADDACTIVITY'::FVSADDACTIVITY
!DEC$ ATTRIBUTES C,DECORATE :: FVSADDACTIVITY
!DEC$ ATTRIBUTES REFERENCE :: IDT, IACTK, INPRMS, NPRMS, RTNCODE

  ! Variables
  integer :: i,idt,iactk,nprms,rtnCode,kode,key
  integer,parameter :: mxtopass = 20
  real(kind = 8) :: inprms(nprms)
  real(kind = 4) :: prms(mxtopass)

  if (.not.VARIANT_SELECTED()) then
     rtnCode = FVS_NO_VARIANT
     return
  end if

  if (ICYC == 0) then
     rtnCode = 3
     return
  end if
  if (idt < IY(ICYC) .or. idt >= IY(NCYC+1)) then
     rtnCode = 2
     return
  end if

  !     33 (COMPUTE) is in the table, but its parameters index the event
  !     monitor's parsed expressions, so it can't come from the API.

  key = iactk
  call OPKEY(key)
  if (key == 0 .or. iactk == 33) then
     rtnCode = 4
     return
  end if
  if (nprms > 0) then
     do i = 1,min(nprms,mxtopass)
        prms(i) = real(inprms(i),kind = 4)
     end do
  end if
  call opadd(idt,iactk,0,nprms,prms,kode)
  if (kode /= 0) then
     rtnCode = 1
  else
     call opincr (IY,ICYC,NCYC)
     rtnCode = 0
  end if
  return
end subroutine fvsAddActivity

subroutine fvsSVSDimSizes(nsvsobjs,ndeadobjs,ncwdobjs, &
     & mxsvsobjs,mxdeadobjs,mxcwdobjs)
  use VARCFG_MOD, only: VARIANT_SELECTED, FVS_NO_VARIANT
  use SVS_STATE_MOD, only: MXSVOB, NSVOBJ, MXDEAD, MXCWD, NCWD, NDEAD
  implicit none
  ! Common blocks
  include "PRGPRM.f90"

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSSVSDIMSIZES
!DEC$ ATTRIBUTES ALIAS:'FVSSVSDIMSIZES':: FVSSVSDIMSIZES
!DEC$ ATTRIBUTES REFERENCE :: NSVSOBJS,NDEADOBJS,NCWDOBJS
!DEC$ ATTRIBUTES REFERENCE :: MXSVSOBJS,MXDEADOBJS,MXCWDOBJS

  ! Variables
  integer :: nsvsobjs,ndeadobjs,ncwdobjs,mxsvsobjs,mxdeadobjs,mxcwdobjs

  if (.not.VARIANT_SELECTED()) then
     nsvsobjs = -FVS_NO_VARIANT
     ndeadobjs = -FVS_NO_VARIANT
     ncwdobjs = -FVS_NO_VARIANT
     mxsvsobjs = -FVS_NO_VARIANT
     mxdeadobjs = -FVS_NO_VARIANT
     mxcwdobjs = -FVS_NO_VARIANT
     return
  end if

  nsvsobjs = NSVOBJ
  ndeadobjs = NDEAD
  ncwdobjs = NCWD
  mxsvsobjs = MXSVOB
  mxdeadobjs = MXDEAD
  mxcwdobjs = MXCWD
  return
end subroutine fvsSVSDimSizes

#ifdef CMPgcc
subroutine fvsSVSObjDataC(namei,nch,actioni,nobjs,attr,rtnCode) &
     & bind(c, name = "fvsSVSObjDataC")
  use APISUBS_MOD, only: fvsSVSObjData
  use iso_c_binding
  implicit none

  !     C-callable version of fvsSVSObjData

  ! Variables
  integer(c_int),bind(c) :: nch,rtnCode,nobjs
  real(c_double),dimension(nobjs),bind(c) :: attr
  character(c_char),dimension(10),bind(c) :: namei,actioni
  character(len=10) :: name
  character(len=4) :: action
  integer :: i

  if (nch == 0 .or. nch > 10) then
     rtnCode = 4
     return
  end if
  name = " "
  do i = 1,nch
     name(i:i) = namei(i)
  end do
  action = "get"
  if (actioni(1) == "s") action = "set"
  call fvsSVSObjData(name,nch,action,nobjs,attr,rtnCode)
  return
end subroutine fvsSVSObjDataC
#endif

subroutine fvsSVSObjData(name,nch,action,nobjs,attr,rtnCode)
  use APISUBS_MOD, only: fvsSVSObjData_CHECKED => fvsSVSObjData
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSSVSOBJDATA
!DEC$ ATTRIBUTES ALIAS:'FVSSVSOBJDATA':: FVSSVSOBJDATA
!DEC$ ATTRIBUTES REFERENCE :: NAME, NCH, ACTION, NOBJS, ATTR, RTNCODE

  ! Variables
  integer :: nch,nobjs,rtnCode
  real(kind = 8)      :: attr(nobjs)
  character(len=10) :: name
  character(len=4)  :: action

  call fvsSVSObjData_CHECKED(name,nch,action,nobjs,attr,rtnCode)
end subroutine fvsSVSObjData

#ifdef CMPgcc
subroutine fvsFFEAttrsC(namei,nch,actioni,nobjs,attr,rtnCode) &
     & bind(c, name = "fvsFFEAttrsC")
  use APISUBS_MOD, only: fvsFFEAttrs
  use iso_c_binding
  implicit none

  !     C-callable version of fvsTreeAttr where namei and actioni are
  !     C-bindings of their correspoinding arguments.

  ! Variables
  integer(c_int),bind(c) :: nch,rtnCode,nobjs
  real(c_double),dimension(nobjs),bind(c) :: attr
  character(c_char),dimension(10),bind(c) :: namei,actioni
  character(len=10) :: name
  character(len=4) :: action
  integer :: i

  if (nch == 0 .or. nch > 10) then
     rtnCode = 4
     return
  end if
  name = " "
  do i = 1,nch
     name(i:i) = namei(i)
  end do
  action = "get"
  if (actioni(1) == "s") action = "set"
  call fvsFFEAttrs(name,nch,action,nobjs,attr,rtnCode)
  return
end subroutine fvsFFEAttrsC
#endif

subroutine fvsFFEAttrs(name,nch,action,nobjs,attr,rtnCode)
  use APISUBS_MOD, only: fvsFFEAttrs_CHECKED => fvsFFEAttrs
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSFFEATTRS
!DEC$ ATTRIBUTES ALIAS:'FVSFFEATTRS':: FVSFFEATTRS
!DEC$ ATTRIBUTES REFERENCE :: NAME, NCH, ACTION, NOBJS, ATTR, RTNCODE

  ! Variables
  integer :: nch,nobjs,rtnCode
  real(kind = 8)      :: attr(nobjs)
  character(len=10) :: name
  character(len=4)  :: action

  call fvsFFEAttrs_CHECKED(name,nch,action,nobjs,attr,rtnCode)
end subroutine fvsFFEAttrs

#ifdef CMPgcc
subroutine fvsUnitConversionC(namei,nch,value,rtnCode) &
     & bind(c, name = "fvsUnitConversionC")
  use APISUBS_MOD, only: fvsUnitConversion
  use iso_c_binding
  implicit none

  !     C-callable version of fvsUnitConversionC where namei is a
  !     C-bindings of name

  ! Variables
  integer(c_int),bind(c) :: nch,rtnCode
  real(c_double),bind(c) :: value
  character(c_char),dimension(15),bind(c) :: namei
  character(len=15) :: name
  integer :: i

  if (nch == 0 .or. nch > 15) then
     rtnCode = 1
     return
  end if
  name = " "
  do i = 1,nch
     name(i:i) = namei(i)
  end do
  call fvsUnitConversion(name,nch,value,rtnCode)
  return
end subroutine fvsUnitConversionC
#endif

subroutine fvsUnitConversion(name,nch,value,rtnCode)
  use APISUBS_MOD, only: fvsUnitConversion_CHECKED => fvsUnitConversion
  implicit none

!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSUNITCONVERSION
!DEC$ ATTRIBUTES ALIAS:'FVSUNITCONVERSION'::FVSUNITCONVERSION
!DEC$ ATTRIBUTES REFERENCE :: NAME, NCH, VALUE, RTNCODE

  ! Variables
  integer :: nch,rtnCode
  real(kind = 8)       :: value
  character(len=15)  :: name

  call fvsUnitConversion_CHECKED(name,nch,value,rtnCode)
end subroutine fvsUnitConversion
