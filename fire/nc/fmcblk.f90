!======================!
!   fire/nc : fmcblk   !
!======================!
! FIRE-NC $Id$
! External compatibility wrapper for FMCBLK_NC_MOD's FMCBLK_NC (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_NC()
  use FMCBLK_NC_MOD, only: FMCBLK_NC_CHECKED => FMCBLK_NC
  implicit none
  call FMCBLK_NC_CHECKED()
  return
end subroutine FMCBLK_NC
