!================================!
!   dbsqlite : dbs_fiavbc_trls   !
!================================!
! DBSQLITE $Id$
! External compatibility wrapper for DBS_FIAVBC_TRLS_MOD's DBS_FIAVBC_TRLS
! (MOD11f). It keeps the legacy external symbol and argument types for API
! clients and any caller not yet using the module.
subroutine DBS_FIAVBC_TRLS
  use DBS_FIAVBC_TRLS_MOD, only: DBS_FIAVBC_TRLS_CHECKED => DBS_FIAVBC_TRLS
  implicit none
  call DBS_FIAVBC_TRLS_CHECKED
  return
end subroutine DBS_FIAVBC_TRLS
