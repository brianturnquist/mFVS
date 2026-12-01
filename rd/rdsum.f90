!================!
!   rd : rdsum   !
!================!
! RD $Id$
! External compatibility wrapper for RDSUM_MOD's RDSUM (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDSUM(N,A1,A2,IYEND)
  use RDSUM_MOD, only: RDSUM_CHECKED => RDSUM
  implicit none
  include 'PRGPRM.f90'
  include 'RDPARM.f90'
  integer :: N
  real :: A1(IRRTRE)
  real :: A2(IRRTRE,41,2)
  integer :: IYEND
  call RDSUM_CHECKED(N,A1,A2,IYEND)
  return
end subroutine RDSUM
