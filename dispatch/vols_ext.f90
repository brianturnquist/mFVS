!=========================!
!   dispatch : vols_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrapper for VOLS_MOD's VOLS (SP12). It keeps the
! legacy external symbol and argument types for callers outside the model and
! for callers not using the module. It is kept apart from the module so that no
! file uses a module it defines.
subroutine VOLS()
  use VOLS_MOD, only: VOLS_CHECKED => VOLS
  implicit none
  call VOLS_CHECKED()
  return
end subroutine VOLS
