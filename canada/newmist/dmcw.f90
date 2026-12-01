!===========================!
!   canada/newmist : dmcw   !
!===========================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMCW_MOD's DMCW (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine DMCW(DMTRCW)
  use DMCW_MOD, only: DMCW_CHECKED => DMCW
  implicit none
  include 'PRGPRM.f90'
  real :: DMTRCW(MAXTRE)
  call DMCW_CHECKED(DMTRCW)
  return
end subroutine DMCW
