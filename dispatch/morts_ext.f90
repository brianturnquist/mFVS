!==========================!
!   dispatch : morts_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrappers for MORTS_MOD's MORTS, MORCON (MOD12 +
! SP10). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine MORTS()
  use MORTS_MOD, only: MORTS_CHECKED => MORTS
  implicit none
  call MORTS_CHECKED()
  return
end subroutine MORTS

subroutine MORCON()
  use MORTS_MOD, only: MORCON_CHECKED => MORCON
  implicit none
  call MORCON_CHECKED()
  return
end subroutine MORCON
