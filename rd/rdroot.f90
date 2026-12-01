!=================!
!   rd : rdroot   !
!=================!
! RD $Id$
! External compatibility wrapper for RDROOT_MOD's RDROOT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDROOT(I,A,ANS,F1,F2,HEI)
  use RDROOT_MOD, only: RDROOT_CHECKED => RDROOT
  implicit none
  integer :: I
  real :: A
  real :: ANS
  real :: F1
  real :: F2
  real :: HEI
  call RDROOT_CHECKED(I,A,ANS,F1,F2,HEI)
  return
end subroutine RDROOT
