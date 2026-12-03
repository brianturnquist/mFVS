!======================!
!   fire/pn : fmcblk   !
!======================!
! FIRE-PN $Id$
! External compatibility wrapper for FMCBLK_PN_MOD's FMCBLK_PN (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_PN()
  use FMCBLK_PN_MOD, only: FMCBLK_PN_CHECKED => FMCBLK_PN
  implicit none
  call FMCBLK_PN_CHECKED()
  return
end subroutine FMCBLK_PN
