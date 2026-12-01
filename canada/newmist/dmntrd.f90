!=============================!
!   canada/newmist : dmntrd   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMNTRD_MOD's DMNTRD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMNTRD()
  use DMNTRD_MOD, only: DMNTRD_CHECKED => DMNTRD
  implicit none
  call DMNTRD_CHECKED()
  return
end subroutine DMNTRD
