!=============================!
!   canada/newmist : dmopts   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMOPTS_MOD's DMOPTS (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMOPTS()
  use DMOPTS_MOD, only: DMOPTS_CHECKED => DMOPTS
  implicit none
  call DMOPTS_CHECKED()
  return
end subroutine DMOPTS
