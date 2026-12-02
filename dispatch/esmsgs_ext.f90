!===========================!
!   dispatch : esmsgs_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ESMSGS_MOD's ESMSGS (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ESMSGS(JOREGT)
  use ESMSGS_MOD, only: ESMSGS_CHECKED => ESMSGS
  implicit none
  integer :: JOREGT
  call ESMSGS_CHECKED(JOREGT)
  return
end subroutine ESMSGS
