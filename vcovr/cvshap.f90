!====================!
!   vcovr : cvshap   !
!====================!
! VCOVR $Id$
! External compatibility wrapper for CVSHAP_MOD's CVSHAP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVSHAP(LTHIN)
  use CVSHAP_MOD, only: CVSHAP_CHECKED => CVSHAP
  implicit none
  logical :: LTHIN
  call CVSHAP_CHECKED(LTHIN)
  return
end subroutine CVSHAP
