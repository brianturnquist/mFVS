!===================!
!   covr : cvbcal   !
!===================!
! COVR $Id$
! External compatibility wrapper for CVBCAL_MOD's CVBCAL (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVBCAL(HTINDX)
  use CVBCAL_MOD, only: CVBCAL_CHECKED => CVBCAL
  implicit none
  integer :: HTINDX(31)
  call CVBCAL_CHECKED(HTINDX)
  return
end subroutine CVBCAL
