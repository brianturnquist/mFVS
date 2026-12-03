!=================================!
!   Stand visualization: SVHABT   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVHABT_MOD's SVHABT (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVHABT(XMOD)
  use SVHABT_MOD, only: SVHABT_CHECKED => SVHABT
  implicit none
  real :: XMOD
  call SVHABT_CHECKED(XMOD)
  return
end subroutine SVHABT
