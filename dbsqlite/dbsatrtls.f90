!==========================!
!   dbsqlite : dbsatrtls   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSATRTLS_MOD's DBSATRTLS (MOD11f). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSATRTLS(IWHO,KODE,TEM)
  use DBSATRTLS_MOD, only: DBSATRTLS_CHECKED => DBSATRTLS
  implicit none
  integer :: IWHO,KODE
  real    :: TEM
  call DBSATRTLS_CHECKED(IWHO,KODE,TEM)
  return
end subroutine DBSATRTLS
