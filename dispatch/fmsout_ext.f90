!===========================!
!   dispatch : fmsout_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for FMSOUT_MOD's FMSOUT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMSOUT(IYR)
  use FMSOUT_MOD, only: FMSOUT_CHECKED => FMSOUT
  implicit none
  integer :: IYR
  call FMSOUT_CHECKED(IYR)
  return
end subroutine FMSOUT
