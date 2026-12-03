!==================================================!
!   Map Region 6 PV/reference codes to habitats   !
!==================================================!
! VBASE $Id$
! External compatibility wrappers for PVREF6_MOD's PVREF6 (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine PVREF6(KARD2,ARRAY2,LPVCOD,LPVREF)
  use PVREF6_MOD, only: PVREF6_CHECKED => PVREF6
  implicit none
  character(len=10) :: KARD2
  real :: ARRAY2
  logical :: LPVCOD
  logical :: LPVREF
  call PVREF6_CHECKED(KARD2,ARRAY2,LPVCOD,LPVREF)
  return
end subroutine PVREF6
