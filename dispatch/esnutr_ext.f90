!===========================!
!   dispatch : esnutr_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ESNUTR_MOD's ESNUTR (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ESNUTR()
  use ESNUTR_MOD, only: ESNUTR_CHECKED => ESNUTR
  implicit none
  call ESNUTR_CHECKED()
  return
end subroutine ESNUTR
