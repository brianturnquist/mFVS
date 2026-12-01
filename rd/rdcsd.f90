!================!
!   rd : rdcsd   !
!================!
! RD $Id$
! External compatibility wrapper for RDCSD_MOD's RDCSD (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDCSD(ISPI,DBHLIM,THRESH,CRIT)
  use RDCSD_MOD, only: RDCSD_CHECKED => RDCSD
  implicit none
  integer :: ISPI
  real :: DBHLIM
  real :: THRESH
  logical :: CRIT
  call RDCSD_CHECKED(ISPI,DBHLIM,THRESH,CRIT)
  return
end subroutine RDCSD
