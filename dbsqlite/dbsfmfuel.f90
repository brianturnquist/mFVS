!==========================!
!   dbsqlite : dbsfmfuel   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMFUEL_MOD's DBSFMFUEL (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMFUEL(IYEAR,NPLT,MSE,LITTER,DUFF,CLT3,CGT3,C3TO6,C6TO12, &
     & CGT12,HERB,CROWN,CTOTAL,PERCDUFF,PERCGT3,PERTRCR,SM25,SM10,KODE)
  use DBSFMFUEL_MOD, only: DBSFMFUEL_CHECKED => DBSFMFUEL
  implicit none
  integer :: IYEAR,PERTRCR,KODE
  character(len=26) :: NPLT
  real    :: MSE,LITTER,DUFF,CLT3,CGT3,C3TO6,C6TO12,CGT12,HERB,CROWN,CTOTAL,&
       & PERCDUFF,PERCGT3,SM25,SM10
  call DBSFMFUEL_CHECKED(IYEAR,NPLT,MSE,LITTER,DUFF,CLT3,CGT3,C3TO6,C6TO12,CGT12,HERB,CROWN,CTOTAL,PERCDUFF,PERCGT3,PERTRCR,SM25,SM10,KODE)
  return
end subroutine DBSFMFUEL
