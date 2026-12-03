!===================================!
!   Generate a random number seed   !
!===================================!
! BASE $Id$
! External compatibility wrappers for GETSED_MOD's GETSED (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine GETSED(SED)
  use GETSED_MOD, only: GETSED_CHECKED => GETSED
  implicit none
  real :: SED
  call GETSED_CHECKED(SED)
  return
end subroutine GETSED
