!=================!
!   cr : pvref3   !
!=================!
! CR $Id$
! External compatibility wrapper for PVREF3_MOD's PVREF3 (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine PVREF3(KARD2,ARRAY2,LPVCOD,LPVREF)
  use PVREF3_MOD, only: PVREF3_CHECKED => PVREF3
  implicit none
  character(len=10) :: KARD2
  real :: ARRAY2
  logical :: LPVCOD
  logical :: LPVREF
  call PVREF3_CHECKED(KARD2,ARRAY2,LPVCOD,LPVREF)
  return
end subroutine PVREF3
