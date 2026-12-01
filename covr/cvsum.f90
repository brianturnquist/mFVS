!==================!
!   covr : cvsum   !
!==================!
! COVR $Id$
! External compatibility wrapper for CVSUM_MOD's CVSUM (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine CVSUM(LTHIN)
  use CVSUM_MOD, only: CVSUM_CHECKED => CVSUM
  implicit none
  logical :: LTHIN
  call CVSUM_CHECKED(LTHIN)
  return
end subroutine CVSUM
