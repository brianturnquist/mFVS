!===================!
!   estb : esaddt   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESADDT_MOD's ESADDT (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESADDT(ICALL)
  use ESADDT_MOD, only: ESADDT_CHECKED => ESADDT
  implicit none
  integer :: ICALL
  call ESADDT_CHECKED(ICALL)
  return
end subroutine ESADDT
