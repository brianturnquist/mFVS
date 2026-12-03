!==================================!
!   Approximate Student t values   !
!==================================!
! BASE $Id$
! External compatibility wrappers for TVALUE_MOD's TVALUE (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TVALUE(N,P,T,IERR)
  use TVALUE_MOD, only: TVALUE_CHECKED => TVALUE
  implicit none
  integer :: N
  real :: P
  real :: T
  integer :: IERR
  call TVALUE_CHECKED(N,P,T,IERR)
  return
end subroutine TVALUE
