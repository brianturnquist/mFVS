!======================!
!   fire/em : fmcblk   !
!======================!
! FIRE-EM $Id$
! External compatibility wrapper for FMCBLK_EM_MOD's FMCBLK_EM (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_EM()
  use FMCBLK_EM_MOD, only: FMCBLK_EM_CHECKED => FMCBLK_EM
  implicit none
  call FMCBLK_EM_CHECKED()
  return
end subroutine FMCBLK_EM
