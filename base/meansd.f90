!===========================================!
!   Compute a mean and standard deviation   !
!===========================================!
! BASE $Id$
! External compatibility wrapper for MEANSD_MOD's MEANSD (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine MEANSD(A,N,ABAR,VAR,STD)
  use MEANSD_MOD, only: MEANSD_CHECKED => MEANSD
  implicit none
  real    :: A(N)
  integer :: N
  double precision :: ABAR,VAR,STD
  call MEANSD_CHECKED(A,N,ABAR,VAR,STD)
  return
end subroutine MEANSD
