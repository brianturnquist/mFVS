!=================================!
!   vdbsqlite : dbscarbbiosumry   !
!=================================!
! External compatibility wrapper for DBSCARBBIOSUMRY_MOD's DBSCARBBIOSUMRY
! (MOD11f). It keeps the legacy external symbol and argument types for API
! clients and any caller not yet using the module.
subroutine DBSCARBBIOSUMRY
  use DBSCARBBIOSUMRY_MOD, only: DBSCARBBIOSUMRY_CHECKED => DBSCARBBIOSUMRY
  implicit none
  call DBSCARBBIOSUMRY_CHECKED
  return
end subroutine DBSCARBBIOSUMRY
