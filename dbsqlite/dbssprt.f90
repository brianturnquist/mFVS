!========================!
!   dbsqlite : dbssprt   !
!========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSSPRT_MOD's DBSSPRT (MOD11g). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine DBSSPRT(CSP,TPASUM,HTAVE,TPATOT,WTHTAVE,TOT,IYEAR)
  use DBSSPRT_MOD, only: DBSSPRT_CHECKED => DBSSPRT
  implicit none
  character(len=3) :: CSP
  real    :: TPASUM,HTAVE,TPATOT,WTHTAVE
  integer :: TOT,IYEAR
  call DBSSPRT_CHECKED(CSP,TPASUM,HTAVE,TPATOT,WTHTAVE,TOT,IYEAR)
  return
end subroutine DBSSPRT
