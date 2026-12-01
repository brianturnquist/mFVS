!=================!
!   rd : rdload   !
!=================!
! RD $Id$
! External compatibility wrapper for RDLOAD_MOD's RDLOAD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDLOAD(A,B,N)
  use RDLOAD_MOD, only: RDLOAD_CHECKED => RDLOAD
  implicit none
  real :: A(N)
  real :: B(N)
  integer :: N
  call RDLOAD_CHECKED(A,B,N)
  return
end subroutine RDLOAD
