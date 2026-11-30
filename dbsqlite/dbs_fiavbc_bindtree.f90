!====================================!
!   dbsqlite : dbs_fiavbc_bindtree    !
!====================================!
! External compatibility wrapper for DBS_FIAVBC_BINDTREE_MOD's
! DBS_FIAVBC_BINDTREE (MOD11f). It keeps the legacy external symbol and
! argument types for API clients and any caller not yet using the module.
subroutine DBS_FIAVBC_BINDTREE(I,ITRNK,COLNUMBER,IRET)
  use DBS_FIAVBC_BINDTREE_MOD, only: DBS_FIAVBC_BINDTREE_CHECKED => DBS_FIAVBC_BINDTREE
  implicit none
  integer :: I,ITRNK,COLNUMBER,IRET
  call DBS_FIAVBC_BINDTREE_CHECKED(I,ITRNK,COLNUMBER,IRET)
  return
end subroutine DBS_FIAVBC_BINDTREE
