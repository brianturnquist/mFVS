!===========================!
!   dbsqlite : dbsfmssnag   !
!===========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMSSNAG_MOD's DBSFMSSNAG (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMSSNAG(IYEAR,NPLT,HCL1,HCL2,HCL3,HCL4,HCL5,HCL6,HCL7, &
     & SCL1,SCL2,SCL3,SCL4,SCL5,SCL6,SCL7,HDSF,KODE)
  use DBSFMSSNAG_MOD, only: DBSFMSSNAG_CHECKED => DBSFMSSNAG
  implicit none
  integer :: IYEAR,KODE
  character(len=26) :: NPLT
  real    :: HCL1,HCL2,HCL3,HCL4,HCL5,HCL6,HCL7,SCL1,SCL2,SCL3,SCL4,SCL5,&
       & SCL6,SCL7,HDSF
  call DBSFMSSNAG_CHECKED(IYEAR,NPLT,HCL1,HCL2,HCL3,HCL4,HCL5,HCL6,HCL7,SCL1,SCL2,SCL3,SCL4,SCL5,SCL6,SCL7,HDSF,KODE)
  return
end subroutine DBSFMSSNAG
