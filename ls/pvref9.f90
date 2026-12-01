!=================!
!   ls : pvref9   !
!=================!
! LS $Id$
! External compatibility wrapper for PVREF9_MOD's PVREF9 (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine PVREF9(KARD2,ARRAY2,LPVCOD,LPVREF)
  use PVREF9_MOD, only: PVREF9_CHECKED => PVREF9
  implicit none
  character(len=10) :: KARD2
  real :: ARRAY2
  logical :: LPVCOD
  logical :: LPVREF
  call PVREF9_CHECKED(KARD2,ARRAY2,LPVCOD,LPVREF)
  return
end subroutine PVREF9
