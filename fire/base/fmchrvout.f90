!===========================!
!   fire/base : fmchrvout   !
!===========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMCHRVOUT_MOD's FMCHRVOUT (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCHRVOUT(IYR)
  use FMCHRVOUT_MOD, only: FMCHRVOUT_CHECKED => FMCHRVOUT
  implicit none
  integer :: IYR
  call FMCHRVOUT_CHECKED(IYR)
  return
end subroutine FMCHRVOUT
