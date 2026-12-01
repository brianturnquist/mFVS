!=============================!
!   fire/vbase : fmsoilheat   !
!=============================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMSOILHEAT_MOD's FMSOILHEAT (SP11 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine FMSOILHEAT(IYR,LNMOUT)
  use FMSOILHEAT_MOD, only: FMSOILHEAT_CHECKED => FMSOILHEAT
  implicit none
  integer :: IYR
  logical :: LNMOUT
  call FMSOILHEAT_CHECKED(IYR,LNMOUT)
  return
end subroutine FMSOILHEAT
