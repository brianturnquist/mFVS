!==========================!
!   vdbsqlite : dbsfmpfc   !
!==========================!
! VDBSQLITE $Id$
! External compatibility wrapper for DBSFMPFC_MOD's DBSFMPFC (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMPFC(NPLT,WINDSP,TEMP,MOIST1,MOIST2,MOIST3,MOIST4,MOIST5, &
     & MOIST6,MOIST7,KODE)
  use DBSFMPFC_MOD, only: DBSFMPFC_CHECKED => DBSFMPFC
  implicit none
  character(len=26) :: NPLT
  real    :: WINDSP,MOIST1,MOIST2,MOIST3,MOIST4,MOIST5,MOIST6,MOIST7
  integer :: TEMP,KODE
  call DBSFMPFC_CHECKED(NPLT,WINDSP,TEMP,MOIST1,MOIST2,MOIST3,MOIST4,MOIST5,MOIST6,MOIST7,KODE)
  return
end subroutine DBSFMPFC
