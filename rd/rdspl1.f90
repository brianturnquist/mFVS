!=================!
!   rd : rdspl1   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSPL1_MOD's RDSPL1 (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSPL1(RCROSS,STNEW,IDI,DIAM,RTD)
  use RDSPL1_MOD, only: RDSPL1_CHECKED => RDSPL1
  implicit none
  real :: RCROSS
  real :: STNEW
  integer :: IDI
  real :: DIAM
  real :: RTD
  call RDSPL1_CHECKED(RCROSS,STNEW,IDI,DIAM,RTD)
  return
end subroutine RDSPL1
