!======================!
!   fire/cr : fmcblk   !
!======================!
! FIRE-CR $Id$
! External compatibility wrapper for FMCBLK_CR_MOD's FMCBLK_CR (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_CR()
  use FMCBLK_CR_MOD, only: FMCBLK_CR_CHECKED => FMCBLK_CR
  implicit none
  call FMCBLK_CR_CHECKED()
  return
end subroutine FMCBLK_CR
