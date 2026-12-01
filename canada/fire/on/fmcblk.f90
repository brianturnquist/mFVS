!=============================!
!   canada/fire/on : fmcblk   !
!=============================!
! CANADA-FIRE-ON $Id$
! External compatibility wrapper for FMCBLK_ON_MOD's FMCBLK_ON (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_ON()
  use FMCBLK_ON_MOD, only: FMCBLK_ON_CHECKED => FMCBLK_ON
  implicit none
  call FMCBLK_ON_CHECKED()
  return
end subroutine FMCBLK_ON
