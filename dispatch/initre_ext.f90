!===========================!
!   dispatch : initre_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for INITRE_MOD's INITRE (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine INITRE()
  use INITRE_MOD, only: INITRE_CHECKED => INITRE
  implicit none
  call INITRE_CHECKED()
  return
end subroutine INITRE
