!===================!
!   estb : esfltr   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESFLTR_MOD's ESFLTR (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESFLTR()
  use ESFLTR_MOD, only: ESFLTR_CHECKED => ESFLTR
  implicit none
  call ESFLTR_CHECKED()
  return
end subroutine ESFLTR
