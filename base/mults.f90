!=============================!
!   Apply model multipliers   !
!=============================!
! BASE $Id$
! External compatibility wrappers for MULTS_MOD's MULTS (MOD13e). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine MULTS(KIND,IDT,XMULT)
  use MULTS_MOD, only: MULTS_CHECKED => MULTS
  implicit none
  include 'PRGPRM.f90'
  include 'CONTRL.f90'
  integer :: KIND
  integer :: IDT
  real :: XMULT(MAXSP)
  call MULTS_CHECKED(KIND,IDT,XMULT)
  return
end subroutine MULTS
