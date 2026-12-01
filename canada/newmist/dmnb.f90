!===========================!
!   canada/newmist : dmnb   !
!===========================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMNB_MOD's DMNB (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine DMNB(RQ,D,CNB)
  use DMNB_MOD, only: DMNB_CHECKED => DMNB
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: RQ
  real :: D
  real :: CNB(0:DSTLEN)
  call DMNB_CHECKED(RQ,D,CNB)
  return
end subroutine DMNB
