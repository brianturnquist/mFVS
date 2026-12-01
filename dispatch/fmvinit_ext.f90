!============================!
!   dispatch : fmvinit_ext   !
!============================!
! DISPATCH $Id$
! External compatibility wrappers for FMVINIT_MOD's FMVINIT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMVINIT()
  use FMVINIT_MOD, only: FMVINIT_CHECKED => FMVINIT
  implicit none
  call FMVINIT_CHECKED()
  return
end subroutine FMVINIT
