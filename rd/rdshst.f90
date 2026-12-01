!=================!
!   rd : rdshst   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSHST_MOD's RDSHST (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSHST()
  use RDSHST_MOD, only: RDSHST_CHECKED => RDSHST
  implicit none
  call RDSHST_CHECKED()
  return
end subroutine RDSHST
