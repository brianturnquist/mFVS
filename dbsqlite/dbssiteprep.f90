!============================!
!   dbsqlite : dbssiteprep   !
!============================!
! DBSQLITE $Id: dbsstats.f 2620 2019-03-08 18:22:51Z nickcrookston $
! External compatibility wrapper for DBSSITEPREP_MOD's DBSSITEPREP (MOD11g).
! It keeps the legacy external symbol and argument types for API clients and
! any caller not yet using the module.
subroutine DBSSITEPREP(NOYEAR,MECHYEAR,BURNYEAR,PCTNONE,PCTMECH,PCTBURN)
  use DBSSITEPREP_MOD, only: DBSSITEPREP_CHECKED => DBSSITEPREP
  implicit none
  integer :: NOYEAR,MECHYEAR,BURNYEAR,PCTNONE,PCTMECH,PCTBURN
  call DBSSITEPREP_CHECKED(NOYEAR,MECHYEAR,BURNYEAR,PCTNONE,PCTMECH,PCTBURN)
  return
end subroutine DBSSITEPREP
