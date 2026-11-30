!=========================!
!   dbsqlite : dbstally   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSTALLY_MOD's DBSTALLY (MOD11g). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSTALLY(PRBSTK,NTALLY,CSP,SUMTPA,SUMPCT,BESTTPA,BESTPCT, &
     & AVEHT,PASTPA,PASPCT,IYEAR,WTAVEHT,TOT,TOTTTPAA,TOTTTPAB,TOTTTPA3)
  use DBSTALLY_MOD, only: DBSTALLY_CHECKED => DBSTALLY
  implicit none
  real    :: PRBSTK,SUMTPA,SUMPCT,BESTTPA,BESTPCT,AVEHT,PASTPA,PASPCT,&
       & WTAVEHT,TOTTTPAA,TOTTTPAB,TOTTTPA3
  integer :: NTALLY,IYEAR,TOT
  character(len=3) :: CSP
  call DBSTALLY_CHECKED(PRBSTK,NTALLY,CSP,SUMTPA,SUMPCT,BESTTPA,BESTPCT,AVEHT,PASTPA,PASPCT,IYEAR,WTAVEHT,TOT,TOTTTPAA,TOTTTPAB,TOTTTPA3)
  return
end subroutine DBSTALLY
