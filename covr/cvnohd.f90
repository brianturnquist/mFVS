!===================!
!   covr : cvnohd   !
!===================!
! COVR $Id$
! External compatibility wrapper for CVNOHD_MOD's CVNOHD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CVNOHD()
  use CVNOHD_MOD, only: CVNOHD_CHECKED => CVNOHD
  implicit none
  call CVNOHD_CHECKED()
  return
end subroutine CVNOHD
