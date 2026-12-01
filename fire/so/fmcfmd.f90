!======================!
!   fire/so : fmcfmd   !
!======================!
! FIRE-SO $Id$
! External compatibility wrapper for FMCFMD_SO_MOD's SOSPDM (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine SOSPDM(D,P,SP,N,WDOM)
  use FMCFMD_SO_MOD, only: SOSPDM_CHECKED => SOSPDM
  implicit none
  include 'PRGPRM.f90'
  real :: D(N)
  real :: P(N)
  integer :: SP(N)
  integer :: N
  real :: WDOM(MAXSP)
  call SOSPDM_CHECKED(D,P,SP,N,WDOM)
  return
end subroutine SOSPDM
