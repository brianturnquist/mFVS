!==========================================!
!   Compute eigenvalues and eigenvectors   !
!==========================================!
! BASE $Id$
! External compatibility wrappers for EIGEN_MOD's EIGEN (MOD13a). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine EIGEN(A,R,N,MV)
  use EIGEN_MOD, only: EIGEN_CHECKED => EIGEN
  implicit none
  double precision :: A(*)
  double precision :: R(*)
  integer :: N
  integer :: MV
  call EIGEN_CHECKED(A,R,N,MV)
  return
end subroutine EIGEN
