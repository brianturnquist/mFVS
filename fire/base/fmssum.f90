!========================!
!   fire/base : fmssum   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSSUM_MOD's FMSSUM (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSSUM(IYR)
  use FMSSUM_MOD, only: FMSSUM_CHECKED => FMSSUM
  implicit none
  integer :: IYR
  call FMSSUM_CHECKED(IYR)
  return
end subroutine FMSSUM
