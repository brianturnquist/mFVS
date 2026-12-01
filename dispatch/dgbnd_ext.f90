!==========================!
!   dispatch : dgbnd_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrapper for DGBND_MOD's DGBND (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine DGBND(ISPC,DBH,DDG)
  use DGBND_MOD, only: DGBND_CHECKED => DGBND
  implicit none
  integer :: ISPC
  real :: DBH
  real :: DDG
  call DGBND_CHECKED(ISPC,DBH,DDG)
  return
end subroutine DGBND
