!==========================!
!   dispatch : crown_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrappers for CROWN_MOD's CROWN, CRCONS (MOD12 +
! SP10). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine CROWN()
  use CROWN_MOD, only: CROWN_CHECKED => CROWN
  implicit none
  call CROWN_CHECKED()
  return
end subroutine CROWN

subroutine CRCONS()
  use CROWN_MOD, only: CRCONS_CHECKED => CRCONS
  implicit none
  call CRCONS_CHECKED()
  return
end subroutine CRCONS
