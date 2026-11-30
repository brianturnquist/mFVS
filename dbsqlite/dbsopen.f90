!========================!
!   dbsqlite : dbsopen   !
!========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSOPEN_MOD's DBSOPEN (MOD11d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine DBSOPEN(LCOUT,LCIN,KODE)
  use DBSOPEN_MOD, only: DBSOPEN_CHECKED => DBSOPEN
  implicit none
  logical :: LCOUT,LCIN
  integer :: KODE
  call DBSOPEN_CHECKED(LCOUT,LCIN,KODE)
  return
end subroutine DBSOPEN
