!==================================!
!   dbsqlite : dbs_fiavbc_cutlst   !
!==================================!
! DBSQLITE $Id$
! External compatibility wrapper for DBS_FIAVBC_CUTLST_MOD's DBS_FIAVBC_CUTLST
! (MOD11f). It keeps the legacy external symbol and argument types for API
! clients and any caller not yet using the module.
subroutine DBS_FIAVBC_CUTLST
  use DBS_FIAVBC_CUTLST_MOD, only: DBS_FIAVBC_CUTLST_CHECKED => DBS_FIAVBC_CUTLST
  implicit none
  call DBS_FIAVBC_CUTLST_CHECKED
  return
end subroutine DBS_FIAVBC_CUTLST
