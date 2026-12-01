!=================!
!   ca : pvref5   !
!=================!
! CA $Id$
! External compatibility wrapper for PVREF5_MOD's PVREF5 (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine PVREF5(KARD2,ARRAY2,LPVCOD,LPVREF)
  use PVREF5_MOD, only: PVREF5_CHECKED => PVREF5
  implicit none
  character(len=10) :: KARD2
  real :: ARRAY2
  logical :: LPVCOD
  logical :: LPVREF
  call PVREF5_CHECKED(KARD2,ARRAY2,LPVCOD,LPVREF)
  return
end subroutine PVREF5
