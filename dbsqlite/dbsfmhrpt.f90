!==========================!
!   dbsqlite : dbsfmhrpt   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMHRPT_MOD's DBSFMHRPT (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMHRPT(IYEAR,NPLT,VAR,VARDIM,KODE)
  use DBSFMHRPT_MOD, only: DBSFMHRPT_CHECKED => DBSFMHRPT
  implicit none
  integer :: IYEAR,VARDIM,KODE
  character(len=26) :: NPLT
  real    :: VAR(VARDIM)
  call DBSFMHRPT_CHECKED(IYEAR,NPLT,VAR,VARDIM,KODE)
  return
end subroutine DBSFMHRPT
