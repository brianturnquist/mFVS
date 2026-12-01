!========================!
!   fire/base : fmdout   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMDOUT_MOD's FMDOUT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMDOUT(IYR)
  use FMDOUT_MOD, only: FMDOUT_CHECKED => FMDOUT
  implicit none
  integer :: IYR
  call FMDOUT_CHECKED(IYR)
  return
end subroutine FMDOUT
