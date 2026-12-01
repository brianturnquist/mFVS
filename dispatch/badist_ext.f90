!===========================!
!   dispatch : badist_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for BADIST_MOD's BADIST (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine BADIST(DEBUG)
  use BADIST_MOD, only: BADIST_CHECKED => BADIST
  implicit none
  logical :: DEBUG
  call BADIST_CHECKED(DEBUG)
  return
end subroutine BADIST
