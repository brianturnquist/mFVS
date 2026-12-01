!=================!
!   rd : rdssiz   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSSIZ_MOD's RDSSIZ (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSSIZ(ISP,A,STCUT,ISL,ISPS,IRTSPC)
  use RDSSIZ_MOD, only: RDSSIZ_CHECKED => RDSSIZ
  implicit none
  include 'PRGPRM.f90'
  include 'RDPARM.f90'
  integer :: ISP
  real :: A
  real :: STCUT(5)
  integer :: ISL
  integer :: ISPS(ITOTSP)
  integer :: IRTSPC(MAXSP)
  call RDSSIZ_CHECKED(ISP,A,STCUT,ISL,ISPS,IRTSPC)
  return
end subroutine RDSSIZ
