!====================!
!   fire/ws : cwhr   !
!====================!
! FIRE-WS $Id$
! External compatibility wrappers for CWHR_MOD's CWHR and PCNETAVG (SP11 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine CWHR(ISP,DBH,FVS_HT,FMICR,FMPROB,CWID,FMITRN,CWXPTS,CCBP,DBHBP,SZDN,CWHR_MOD,CWHR_WT)
  use CWHR_MOD, only: CWHR_CHECKED => CWHR
  implicit none
  integer :: ISP(FMITRN)
  real :: DBH(FMITRN)
  real :: FVS_HT(FMITRN)
  integer :: FMICR(FMITRN)
  real :: FMPROB(FMITRN)
  real :: CWID(FMITRN)
  integer :: FMITRN
  real :: CWXPTS(4,2)
  real :: CCBP(3)
  real :: DBHBP(4)
  character(len=3) :: SZDN
  integer :: CWHR_MOD(4)
  real :: CWHR_WT(4)
  call CWHR_CHECKED(ISP,DBH,FVS_HT,FMICR,FMPROB,CWID,FMITRN,CWXPTS,CCBP,DBHBP,SZDN,CWHR_MOD,CWHR_WT)
  return
end subroutine CWHR

function PCNETAVG(GROSSPERCENTCOVER)
  use CWHR_MOD, only: PCNETAVG_CHECKED => PCNETAVG
  implicit none
  real :: GROSSPERCENTCOVER
  real :: PCNETAVG
  PCNETAVG = PCNETAVG_CHECKED(GROSSPERCENTCOVER)
  return
end function PCNETAVG
