!=========================!
!   fire/vbase : fmsnag   !
!=========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMSNAG_MOD's FMSNAG (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSNAG(IYR,YR1)
  use FMSNAG_MOD, only: FMSNAG_CHECKED => FMSNAG
  implicit none
  integer :: IYR
  integer :: YR1
  call FMSNAG_CHECKED(IYR,YR1)
  return
end subroutine FMSNAG
