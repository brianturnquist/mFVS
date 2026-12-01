!========================!
!   fire/base : excfim   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for EXCFIM_STUB_MOD's EXCFIM (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine EXCFIM()
  use EXCFIM_STUB_MOD, only: EXCFIM_CHECKED => EXCFIM
  implicit none
  call EXCFIM_CHECKED()
  return
end subroutine EXCFIM
