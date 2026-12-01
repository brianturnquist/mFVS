!============================================!
!   Compute crown ratios and crown changes   !
!============================================!
! CANADA-BC $Id$
! External compatibility wrapper for CROWN_BC_MOD's CRNMD (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CRNMD(IISP,YCON,YD,YH,YBAL,YCR,YSD)
  use CROWN_BC_MOD, only: CRNMD_CHECKED => CRNMD
  implicit none
  integer :: IISP
  real :: YCON
  real :: YD
  real :: YH
  real :: YBAL
  real :: YCR
  real :: YSD
  call CRNMD_CHECKED(IISP,YCON,YD,YH,YBAL,YCR,YSD)
  return
end subroutine CRNMD
