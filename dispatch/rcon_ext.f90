!=========================!
!   dispatch : rcon_ext   !
!=========================!
! DISPATCH $Id$
! External compatibility wrapper for RCON_MOD's RCON (MOD12 + SP10). It keeps
! the legacy external symbol and argument types for callers outside the model
! and for callers not using the module. It is kept apart from the module so
! that no file uses a module it defines.
subroutine RCON()
  use RCON_MOD, only: RCON_CHECKED => RCON
  implicit none
  call RCON_CHECKED()
  return
end subroutine RCON
