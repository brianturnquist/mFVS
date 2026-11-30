!==========================!
!   dbsqlite : dbsfmburn   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMBURN_MOD's DBSFMBURN (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMBURN(IYEAR,NPLT,ONEHR,TENHR,HUNDHR,THOUSHR,DUFF,LIVEW, &
     & LIVEH,MFWIND,SLOPE,FLAME,SCORCH,FTYPE,FM,WT,KODE)
  use DBSFMBURN_MOD, only: DBSFMBURN_CHECKED => DBSFMBURN
  implicit none
  integer :: IYEAR,SLOPE,FM(4),KODE
  character(len=26) :: NPLT
  real    :: ONEHR,TENHR,HUNDHR,THOUSHR,DUFF,LIVEW,LIVEH,MFWIND,FLAME,&
       & SCORCH,WT(4)
  character(len=8) :: FTYPE
  call DBSFMBURN_CHECKED(IYEAR,NPLT,ONEHR,TENHR,HUNDHR,THOUSHR,DUFF,LIVEW,LIVEH,MFWIND,SLOPE,FLAME,SCORCH,FTYPE,FM,WT,KODE)
  return
end subroutine DBSFMBURN
