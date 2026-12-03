!===================================!
!   Initialize debugging controls   !
!===================================!
! BASE $Id$
! External compatibility wrappers for DBINIT_MOD's DBINIT (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DBINIT()
  use DBINIT_MOD, only: DBINIT_CHECKED => DBINIT
  implicit none
  call DBINIT_CHECKED()
  return
end subroutine DBINIT
