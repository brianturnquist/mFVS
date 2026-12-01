!================!
!   rd : rdstp   !
!================!
! RD $Id$
! External compatibility wrapper for RDSTP_MOD's RDSTP (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDSTP(ISL,IISP,DEN,DIAM,RTD)
  use RDSTP_MOD, only: RDSTP_CHECKED => RDSTP
  implicit none
  integer :: ISL
  integer :: IISP
  real :: DEN
  real :: DIAM
  real :: RTD
  call RDSTP_CHECKED(ISL,IISP,DEN,DIAM,RTD)
  return
end subroutine RDSTP
