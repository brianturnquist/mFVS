!===================!
!   estb : estump   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESTUMP_MOD's ESTUMP (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESTUMP(JSSP,DBH,PREM,JPLOT,ISHAG)
  use ESTUMP_MOD, only: ESTUMP_CHECKED => ESTUMP
  implicit none
  integer :: JSSP
  real :: DBH
  real :: PREM
  integer :: JPLOT
  integer :: ISHAG
  call ESTUMP_CHECKED(JSSP,DBH,PREM,JPLOT,ISHAG)
  return
end subroutine ESTUMP
