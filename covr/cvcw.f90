!=================!
!   covr : cvcw   !
!=================!
! COVR $Id$
! External compatibility wrapper for CVCW_MOD's CVCW (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine CVCW(LTHIN)
  use CVCW_MOD, only: CVCW_CHECKED => CVCW
  implicit none
  logical :: LTHIN
  call CVCW_CHECKED(LTHIN)
  return
end subroutine CVCW
