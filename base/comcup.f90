!======================================!
!   Coordinate tree list compression   !
!======================================!
! BASE $Id$
! External compatibility wrappers for COMCUP_MOD's COMCUP (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine COMCUP()
  use COMCUP_MOD, only: COMCUP_CHECKED => COMCUP
  implicit none
  call COMCUP_CHECKED()
  return
end subroutine COMCUP
