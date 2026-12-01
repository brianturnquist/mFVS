!=============================!
!   canada/newmist : dmfshd   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMFSHD_MOD's DMFSHD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMFSHD()
  use DMFSHD_MOD, only: DMFSHD_CHECKED => DMFSHD
  implicit none
  call DMFSHD_CHECKED()
  return
end subroutine DMFSHD
