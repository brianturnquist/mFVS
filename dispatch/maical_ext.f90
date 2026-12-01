!===========================!
!   dispatch : maical_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for MAICAL_MOD's MAICAL (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine MAICAL()
  use MAICAL_MOD, only: MAICAL_CHECKED => MAICAL
  implicit none
  call MAICAL_CHECKED()
  return
end subroutine MAICAL
