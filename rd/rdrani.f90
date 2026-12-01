!=================!
!   rd : rdrani   !
!=================!
! RD $Id$
! External compatibility wrapper for RDRANI_MOD's RDRANI (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDRANI(SSEED)
  use RDRANI_MOD, only: RDRANI_CHECKED => RDRANI
  implicit none
  real :: SSEED
  call RDRANI_CHECKED(SSEED)
  return
end subroutine RDRANI
