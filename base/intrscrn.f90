!=====================!
!   base : intrscrn   !
!=====================!
! BASE $Id$
! External compatibility wrappers for INTRSCRN_MOD's INTRSCRN (MOD13c). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.

subroutine INTRSCRN(I,ISDSP,SDLO,SDHI,LDELTR)
  use INTRSCRN_MOD, only: INTRSCRN_CHECKED => INTRSCRN
  implicit none
  integer :: I
  integer :: ISDSP
  real :: SDLO
  real :: SDHI
  logical :: LDELTR
  call INTRSCRN_CHECKED(I,ISDSP,SDLO,SDHI,LDELTR)
  return
end subroutine INTRSCRN
