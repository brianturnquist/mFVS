!===================!
!   estb : esetpr   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESETPR_MOD's ESETPR (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESETPR(METH,ZMECH,ZBURN,PNONE,PMECH,PBURN,IALN,IDSDAT,KDT,IP)
  use ESETPR_MOD, only: ESETPR_CHECKED => ESETPR
  implicit none
  integer :: METH
  real :: ZMECH
  real :: ZBURN
  real :: PNONE
  real :: PMECH
  real :: PBURN
  integer :: IALN(3)
  integer :: IDSDAT
  integer :: KDT
  integer :: IP
  call ESETPR_CHECKED(METH,ZMECH,ZBURN,PNONE,PMECH,PBURN,IALN,IDSDAT,KDT,IP)
  return
end subroutine ESETPR
