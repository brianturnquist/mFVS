!=================!
!   rd : rdzero   !
!=================!
! RD $Id$
! External compatibility wrapper for RDZERO_MOD's RDZERO (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDZERO()
  use RDZERO_MOD, only: RDZERO_CHECKED => RDZERO
  implicit none
  call RDZERO_CHECKED()
  return
end subroutine RDZERO
