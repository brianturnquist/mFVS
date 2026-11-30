!========================!
!   dbsqlite : dbstrls   !
!========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSTRLS_MOD's DBSTRLS (MOD11f). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine DBSTRLS(IWHO,KODE,TEM)
  use DBSTRLS_MOD, only: DBSTRLS_CHECKED => DBSTRLS
  implicit none
  integer :: IWHO,KODE
  real    :: TEM
  call DBSTRLS_CHECKED(IWHO,KODE,TEM)
  return
end subroutine DBSTRLS
