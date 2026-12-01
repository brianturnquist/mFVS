!===========================!
!   dispatch : cwcalc_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for CWCALC_MOD's CWCALC (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine CWCALC(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
  use CWCALC_MOD, only: CWCALC_CHECKED => CWCALC
  implicit none
  integer :: ISPC
  real :: P
  real :: D
  real :: H
  real :: CR
  integer :: IICR
  real :: CW
  integer :: IWHO
  integer :: JOSTND
  call CWCALC_CHECKED(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
  return
end subroutine CWCALC
