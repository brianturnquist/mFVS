!=================!
!   cr : pvref2   !
!=================!
! CR $Id$
! External compatibility wrapper for PVREF2_MOD's PVREF2 (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine PVREF2(KARD2,ARRAY2,LPVCOD,LPVREF)
  use PVREF2_MOD, only: PVREF2_CHECKED => PVREF2
  implicit none
  character(len=10) :: KARD2
  real :: ARRAY2
  logical :: LPVCOD
  logical :: LPVREF
  call PVREF2_CHECKED(KARD2,ARRAY2,LPVCOD,LPVREF)
  return
end subroutine PVREF2
