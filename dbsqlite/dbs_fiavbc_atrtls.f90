!==================================!
!   dbsqlite : dbs_fiavbc_atrtls   !
!==================================!
! DBSQLITE $Id$
! External compatibility wrapper for DBS_FIAVBC_ATRTLS_MOD's DBS_FIAVBC_ATRTLS
! (MOD11f). It keeps the legacy external symbol and argument types for API
! clients and any caller not yet using the module.
subroutine DBS_FIAVBC_ATRTLS
  use DBS_FIAVBC_ATRTLS_MOD, only: DBS_FIAVBC_ATRTLS_CHECKED => DBS_FIAVBC_ATRTLS
  implicit none
  call DBS_FIAVBC_ATRTLS_CHECKED
  return
end subroutine DBS_FIAVBC_ATRTLS
