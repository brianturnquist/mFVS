!==========================!
!   dbsqlite : dbsprssql   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSPRSSQL_MOD's DBSPRSSQL (MOD11d). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSPRSSQL(ORIGSTR,LSCHED,KODE)
  use DBSPRSSQL_MOD, only: DBSPRSSQL_CHECKED => DBSPRSSQL
  implicit none
  character(LEN = *) :: ORIGSTR
  logical :: LSCHED
  integer :: KODE
  call DBSPRSSQL_CHECKED(ORIGSTR,LSCHED,KODE)
  return
end subroutine DBSPRSSQL
