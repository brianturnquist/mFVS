!===========================!
!   dispatch : esgent_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ESGENT_MOD's ESGENT (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ESGENT(ITRNIN)
  use ESGENT_MOD, only: ESGENT_CHECKED => ESGENT
  implicit none
  integer :: ITRNIN
  call ESGENT_CHECKED(ITRNIN)
  return
end subroutine ESGENT
