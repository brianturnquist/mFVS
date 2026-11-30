!==============================!
!   vdbsqlite : dbsreference   !
!==============================!
! External compatibility wrapper for DBSREFERENCE_MOD's DBSREFERENCE (MOD11d).
! It keeps the legacy external symbol and argument types for API clients and
! any caller not yet using the module.
subroutine DBSREFERENCE
  use DBSREFERENCE_MOD, only: DBSREFERENCE_CHECKED => DBSREFERENCE
  implicit none
  call DBSREFERENCE_CHECKED
  return
end subroutine DBSREFERENCE
