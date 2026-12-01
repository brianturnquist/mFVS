!===================!
!   covr : cvclas   !
!===================!
! COVR $Id$
! External compatibility wrapper for CVCLAS_MOD's CVCLAS (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVCLAS(LTHIN)
  use CVCLAS_MOD, only: CVCLAS_CHECKED => CVCLAS
  implicit none
  logical :: LTHIN
  call CVCLAS_CHECKED(LTHIN)
  return
end subroutine CVCLAS
