!=============================!
!   canada/newmist : dmshap   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMSHAP_MOD's DMSHAP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMSHAP(DMTRCW,IDMSHP)
  use DMSHAP_MOD, only: DMSHAP_CHECKED => DMSHAP
  implicit none
  include 'PRGPRM.f90'
  real :: DMTRCW(MAXTRE)
  integer :: IDMSHP(MAXTRE)
  call DMSHAP_CHECKED(DMTRCW,IDMSHP)
  return
end subroutine DMSHAP
