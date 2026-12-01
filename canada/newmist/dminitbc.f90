!===============================!
!   canada/newmist : dminitbc   !
!===============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMINITBC_MOD's DMINIT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMINIT()
  use DMINITBC_MOD, only: DMINIT_CHECKED => DMINIT
  implicit none
  call DMINIT_CHECKED()
  return
end subroutine DMINIT
