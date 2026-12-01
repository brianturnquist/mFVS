!==========================!
!   fire/base : fmcrbout   !
!==========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMCRBOUT_MOD's FMCRBOUT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMCRBOUT(IYR)
  use FMCRBOUT_MOD, only: FMCRBOUT_CHECKED => FMCRBOUT
  implicit none
  integer :: IYR
  call FMCRBOUT_CHECKED(IYR)
  return
end subroutine FMCRBOUT
