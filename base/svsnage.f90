!==================================!
!   Stand visualization: SVSNAGE   !
!==================================!
! BASE $Id$
! External compatibility wrappers for SVSNAGE_MOD's SVSNAGE (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVSNAGE(IYEAR,IDEAD,SNCRDI,SNCRTO,SNHT,SNDI)
  use SVSNAGE_MOD, only: SVSNAGE_CHECKED => SVSNAGE
  implicit none
  integer :: IYEAR
  integer :: IDEAD
  real :: SNCRDI
  real :: SNCRTO
  real :: SNHT
  real :: SNDI
  call SVSNAGE_CHECKED(IYEAR,IDEAD,SNCRDI,SNCRTO,SNHT,SNDI)
  return
end subroutine SVSNAGE
