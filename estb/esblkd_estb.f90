!===================!
!   estb : esblkd   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESBLKD_ESTB_MOD's ESBLKD_ESTB (SP09 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine ESBLKD_ESTB()
  use ESBLKD_ESTB_MOD, only: ESBLKD_ESTB_CHECKED => ESBLKD_ESTB
  implicit none
  call ESBLKD_ESTB_CHECKED()
  return
end subroutine ESBLKD_ESTB
