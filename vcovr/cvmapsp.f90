!=====================!
!   vcovr : cvmapsp   !
!=====================!
! VCOVR $Id$
! External compatibility wrapper for CVMAPSP_MOD's CVMAPSP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVMAPSP(MAPISP)
  use CVMAPSP_MOD, only: CVMAPSP_CHECKED => CVMAPSP
  implicit none
  integer :: MAPISP(49)
  call CVMAPSP_CHECKED(MAPISP)
  return
end subroutine CVMAPSP
