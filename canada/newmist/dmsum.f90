!============================!
!   canada/newmist : dmsum   !
!============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMSUM_MOD's DMSUM (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine DMSUM(DMTRCW,IDMSHP)
  use DMSUM_MOD, only: DMSUM_CHECKED => DMSUM
  implicit none
  include 'PRGPRM.f90'
  real :: DMTRCW(MAXTRE)
  integer :: IDMSHP(MAXTRE)
  call DMSUM_CHECKED(DMTRCW,IDMSHP)
  return
end subroutine DMSUM
