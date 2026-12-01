!=============================!
!   dispatch : dbssumry_ext   !
!=============================!
! DISPATCH $Id$
! External compatibility wrapper for DBSSUMRY_MOD's DBSSUMRY2 (MOD12 + SP10).
! It keeps the legacy external symbol and argument types for callers outside
! the model and for callers not using the module. It is kept apart from the
! module so that no file uses a module it defines.
subroutine DBSSUMRY2()
  use DBSSUMRY_MOD, only: DBSSUMRY2_CHECKED => DBSSUMRY2
  implicit none
  call DBSSUMRY2_CHECKED()
  return
end subroutine DBSSUMRY2
