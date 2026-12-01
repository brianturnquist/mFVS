!=============================!
!   canada/newmist : dmndmr   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMNDMR_MOD's DMNDMR (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMNDMR()
  use DMNDMR_MOD, only: DMNDMR_CHECKED => DMNDMR
  implicit none
  call DMNDMR_CHECKED()
  return
end subroutine DMNDMR
