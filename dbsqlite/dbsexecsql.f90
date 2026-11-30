!===========================!
!   dbsqlite : dbsexecsql   !
!===========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSEXECSQL_MOD's DBSEXECSQL (MOD11d). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSEXECSQL(SQLCMD,ICONN,LSCHED,IRC)
  use DBSEXECSQL_MOD, only: DBSEXECSQL_CHECKED => DBSEXECSQL
  implicit none
  character(len=*) :: SQLCMD
  integer :: ICONN,IRC
  logical :: LSCHED
  call DBSEXECSQL_CHECKED(SQLCMD,ICONN,LSCHED,IRC)
  return
end subroutine DBSEXECSQL
