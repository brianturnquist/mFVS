!=============================!
!   canada/newmist : dmmdmr   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMMDMR_MOD's DMMDMR (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMMDMR(NEW,OLD)
  use DMMDMR_MOD, only: DMMDMR_CHECKED => DMMDMR
  implicit none
  include 'PRGPRM.f90'
  integer :: NEW(MAXTRE)
  integer :: OLD(MAXTRE)
  call DMMDMR_CHECKED(NEW,OLD)
  return
end subroutine DMMDMR
