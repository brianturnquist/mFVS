!======================!
!   fire/sn : fmcblk   !
!======================!
! FIRE-SN $Id$
! External compatibility wrapper for FMCBLK_SN_MOD's FMCBLK_SN (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_SN()
  use FMCBLK_SN_MOD, only: FMCBLK_SN_CHECKED => FMCBLK_SN
  implicit none
  call FMCBLK_SN_CHECKED()
  return
end subroutine FMCBLK_SN
