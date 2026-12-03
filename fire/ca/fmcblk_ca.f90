!======================!
!   fire/ca : fmcblk   !
!======================!
! FIRE-CA $Id$
! External compatibility wrapper for FMCBLK_CA_MOD's FMCBLK_CA (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_CA()
  use FMCBLK_CA_MOD, only: FMCBLK_CA_CHECKED => FMCBLK_CA
  implicit none
  call FMCBLK_CA_CHECKED()
  return
end subroutine FMCBLK_CA
