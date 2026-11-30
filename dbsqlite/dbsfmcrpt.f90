!==========================!
!   dbsqlite : dbsfmcrpt   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMCRPT_MOD's DBSFMCRPT (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMCRPT(IYEAR,NPLT,VAR,VARDIM,KODE)
  use DBSFMCRPT_MOD, only: DBSFMCRPT_CHECKED => DBSFMCRPT
  implicit none
  integer :: IYEAR,VARDIM,KODE
  character(len=26) :: NPLT
  real    :: VAR(VARDIM)
  call DBSFMCRPT_CHECKED(IYEAR,NPLT,VAR,VARDIM,KODE)
  return
end subroutine DBSFMCRPT
