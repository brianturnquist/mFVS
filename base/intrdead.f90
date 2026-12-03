!=====================!
!   base : intrdead   !
!=====================!
! BASE $Id$
! External compatibility wrappers for INTRDEAD_MOD's INTRDEAD (MOD13c). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.

subroutine INTRDEAD(I,ITH)
  use INTRDEAD_MOD, only: INTRDEAD_CHECKED => INTRDEAD
  implicit none
  integer :: I
  integer :: ITH
  call INTRDEAD_CHECKED(I,ITH)
  return
end subroutine INTRDEAD
