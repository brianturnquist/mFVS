!======================!
!   fire/cs : fmcblk   !
!======================!
! FIRE-CS $Id$
! External compatibility wrapper for FMCBLK_CS_MOD's FMCBLK_CS (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_CS()
  use FMCBLK_CS_MOD, only: FMCBLK_CS_CHECKED => FMCBLK_CS
  implicit none
  call FMCBLK_CS_CHECKED()
  return
end subroutine FMCBLK_CS
