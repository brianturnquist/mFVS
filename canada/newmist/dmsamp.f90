!=============================!
!   canada/newmist : dmsamp   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMSAMP_MOD's DMSAMP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMSAMP(TOTD,D,CNB,PROP,S)
  use DMSAMP_MOD, only: DMSAMP_CHECKED => DMSAMP
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  real :: TOTD
  real :: D
  real :: CNB(0:DSTLEN)
  real :: PROP
  integer :: S
  call DMSAMP_CHECKED(TOTD,D,CNB,PROP,S)
  return
end subroutine DMSAMP
