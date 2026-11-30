!=======================!
!   dbsqlite : dbsprs   !
!=======================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSPRS_MOD's DBSPRS (MOD11d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine DBSPRS(TOKEN,SOURCE,DELIMSTR)
  use DBSPRS_MOD, only: DBSPRS_CHECKED => DBSPRS
  implicit none
  character(LEN = *) :: TOKEN,SOURCE,DELIMSTR
  call DBSPRS_CHECKED(TOKEN,SOURCE,DELIMSTR)
  return
end subroutine DBSPRS
