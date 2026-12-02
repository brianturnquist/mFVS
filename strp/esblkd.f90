!===================!
!   strp : esblkd   !
!===================!
! STRP $Id$
! External compatibility wrapper for ESBLKD_STRP_MOD's ESBLKD_STRP (SP09 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine ESBLKD_STRP()
  use ESBLKD_STRP_MOD, only: ESBLKD_STRP_CHECKED => ESBLKD_STRP
  implicit none
  call ESBLKD_STRP_CHECKED()
  return
end subroutine ESBLKD_STRP
