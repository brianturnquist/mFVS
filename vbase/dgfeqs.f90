!==============================================!
!   Diameter growth equations shared by DGFs   !
!==============================================!
! VBASE $Id$

!  EACH ROUTINE HOLDS ONE EQUATION THAT SEVERAL VARIANTS' **DGF** USE
!  UNCHANGED.  CALLERS KEEP THEIR OWN SPECIES SELECTION, TREE VARIABLES,
!  BARK CALLS, DIAGNOSTICS, PERIOD CONVERSION AND FINAL CLAMP.
! External compatibility wrappers for DGFEQS_MOD's DGFRWGS, RWGSDG, DGFRA,
! DGFJUN, DGFCOA, DGFCOB (MOD12f). They keep the legacy external symbol and
! argument types for any caller not using the module.
subroutine DGFRWGS(I,ISPC,D,CR,BAL,PRD,CONSPP,DEBUG,PBAL,DDS)
  use DGFEQS_MOD, only: DGFRWGS_CHECKED => DGFRWGS
  implicit none
  integer :: I
  integer :: ISPC
  real :: D
  real :: CR
  real :: BAL
  real :: PRD
  real :: CONSPP
  logical :: DEBUG
  real :: PBAL
  real :: DDS
  call DGFRWGS_CHECKED(I,ISPC,D,CR,BAL,PRD,CONSPP,DEBUG,PBAL,DDS)
  return
end subroutine DGFRWGS
subroutine RWGSDG(ISPC,D,H,CR,PBAL,PRD,CONSPP,DGLT,BRAT,DDS)
  use DGFEQS_MOD, only: RWGSDG_CHECKED => RWGSDG
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: CR
  real :: PBAL
  real :: PRD
  real :: CONSPP
  real :: DGLT
  real :: BRAT
  real :: DDS
  call RWGSDG_CHECKED(ISPC,D,H,CR,PBAL,PRD,CONSPP,DGLT,BRAT,DDS)
  return
end subroutine RWGSDG
subroutine DGFRA(ISPC,D,BARK,DIAGR,DDS)
  use DGFEQS_MOD, only: DGFRA_CHECKED => DGFRA
  implicit none
  integer :: ISPC
  real :: D
  real :: BARK
  real :: DIAGR
  real :: DDS
  call DGFRA_CHECKED(ISPC,D,BARK,DIAGR,DDS)
  return
end subroutine DGFRA
function DGFJUN(DPP,BATEM,SI)
  use DGFEQS_MOD, only: DGFJUN_CHECKED => DGFJUN
  implicit none
  real :: DPP
  real :: BATEM
  real :: SI
  real :: DGFJUN
  DGFJUN = DGFJUN_CHECKED(DPP,BATEM,SI)
  return
end function DGFJUN
function DGFCOA(DPP,BA,SI)
  use DGFEQS_MOD, only: DGFCOA_CHECKED => DGFCOA
  implicit none
  real :: DPP
  real :: BA
  real :: SI
  real :: DGFCOA
  DGFCOA = DGFCOA_CHECKED(DPP,BA,SI)
  return
end function DGFCOA
function DGFCOB(DPP,BATEM,SI,BAUTBA)
  use DGFEQS_MOD, only: DGFCOB_CHECKED => DGFCOB
  implicit none
  real :: DPP
  real :: BATEM
  real :: SI
  real :: BAUTBA
  real :: DGFCOB
  DGFCOB = DGFCOB_CHECKED(DPP,BATEM,SI,BAUTBA)
  return
end function DGFCOB
