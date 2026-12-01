!===========================!
!   dispatch : forkod_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for FORKOD_MOD's FORKOD (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FORKOD()
  use FORKOD_MOD, only: FORKOD_CHECKED => FORKOD
  implicit none
  call FORKOD_CHECKED()
  return
end subroutine FORKOD
