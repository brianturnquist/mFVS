!=========================!
!   dbsqlite : dbsstats   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSSTATS_MOD's DBSSTATS (MOD11f). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSSTATS(SPECCD,TPA,BAREA,CFVOL,BFVOL,AGBIO,AGCARB,STDIST1, &
     & STDIST2,STDIST3,STDIST4,STDIST5,STDIST6,STDIST7,STDIST8,STDIST9, &
     & LABEL,TBL,IYEAR)
  use DBSSTATS_MOD, only: DBSSTATS_CHECKED => DBSSTATS
  implicit none
  character(len=4) :: SPECCD
  real    :: TPA,BAREA,CFVOL,BFVOL,AGBIO,AGCARB,STDIST1,STDIST2,STDIST3,&
       & STDIST4,STDIST5,STDIST6,STDIST7,STDIST8,STDIST9
  character(len=19) :: LABEL
  integer :: TBL,IYEAR
  call DBSSTATS_CHECKED(SPECCD,TPA,BAREA,CFVOL,BFVOL,AGBIO,AGCARB,STDIST1,STDIST2,STDIST3,STDIST4,STDIST5,STDIST6,STDIST7,STDIST8,STDIST9,LABEL,TBL,IYEAR)
  return
end subroutine DBSSTATS
