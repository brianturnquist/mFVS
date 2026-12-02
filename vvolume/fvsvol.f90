!======================!
!   vvolume : fvsvol   !
!======================!
! VVOLUME $Id$
! External compatibility wrapper for FVSVOL_VVOLUME_MOD's FVSVOL (SP12). It
! keeps the legacy external symbol for any caller not using the module.
! FVSVOL's ENTRY points are dispatched (NATCRS_MOD).
subroutine FVSVOL()
  use FVSVOL_VVOLUME_MOD, only: FVSVOL_CHECKED => FVSVOL
  implicit none
  call FVSVOL_CHECKED()
  return
end subroutine FVSVOL
