!======================!
!   fire/ec : fmcblk   !
!======================!
! FIRE-EC $Id$
! External compatibility wrapper for FMCBLK_EC_MOD's FMCBLK_EC (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_EC()
  use FMCBLK_EC_MOD, only: FMCBLK_EC_CHECKED => FMCBLK_EC
  implicit none
  call FMCBLK_EC_CHECKED()
  return
end subroutine FMCBLK_EC
