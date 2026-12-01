!=================!
!   rd : rdspl2   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSPL2_MOD's RDSPL2 (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSPL2(RCEN,IDI,DIAM,RTD)
  use RDSPL2_MOD, only: RDSPL2_CHECKED => RDSPL2
  implicit none
  real :: RCEN
  integer :: IDI
  real :: DIAM
  real :: RTD
  call RDSPL2_CHECKED(RCEN,IDI,DIAM,RTD)
  return
end subroutine RDSPL2
