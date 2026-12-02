!===========================!
!   dispatch : esuckr_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ESUCKR_MOD's ESUCKR (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ESUCKR()
  use ESUCKR_MOD, only: ESUCKR_CHECKED => ESUCKR
  implicit none
  call ESUCKR_CHECKED()
  return
end subroutine ESUCKR
