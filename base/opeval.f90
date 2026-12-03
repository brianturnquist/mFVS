!===================================!
!   Evaluate activity expressions   !
!===================================!
! BASE $Id$
! External compatibility wrappers for OPEVAL_MOD's OPEVAL (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPEVAL(IREFN,IRC)
  use OPEVAL_MOD, only: OPEVAL_CHECKED => OPEVAL
  implicit none
  integer :: IREFN
  integer :: IRC
  call OPEVAL_CHECKED(IREFN,IRC)
  return
end subroutine OPEVAL
