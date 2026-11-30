!========================!
!   dbsqlite : dbscuts   !
!========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSCUTS_MOD's DBSCUTS (MOD11f). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine DBSCUTS(IWHO,KODE)
  use DBSCUTS_MOD, only: DBSCUTS_CHECKED => DBSCUTS
  implicit none
  integer :: IWHO,KODE
  call DBSCUTS_CHECKED(IWHO,KODE)
  return
end subroutine DBSCUTS
