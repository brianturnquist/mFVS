!===========================!
!   dispatch : disply_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for DISPLY_MOD's DISPLY (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine DISPLY()
  use DISPLY_MOD, only: DISPLY_CHECKED => DISPLY
  implicit none
  call DISPLY_CHECKED()
  return
end subroutine DISPLY
