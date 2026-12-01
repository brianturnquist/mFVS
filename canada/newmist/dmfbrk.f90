!=============================!
!   canada/newmist : dmfbrk   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMFBRK_MOD's DMFBRK (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMFBRK()
  use DMFBRK_MOD, only: DMFBRK_CHECKED => DMFBRK
  implicit none
  call DMFBRK_CHECKED()
  return
end subroutine DMFBRK
