!=========================!
!   dbsqlite : dbsclose   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSCLOSE_MOD's DBSCLOSE (MOD11d). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSCLOSE(LCOUT,LCIN)
  use DBSCLOSE_MOD, only: DBSCLOSE_CHECKED => DBSCLOSE
  implicit none
  logical :: LCOUT,LCIN
  call DBSCLOSE_CHECKED(LCOUT,LCIN)
  return
end subroutine DBSCLOSE
