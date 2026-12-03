!=================================!
!   Stand visualization: SVDFLN   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVDFLN_MOD's SVDFLN (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVDFLN(X1,Y1,X2,Y2,A,B,KODE)
  use SVDFLN_MOD, only: SVDFLN_CHECKED => SVDFLN
  implicit none
  real :: X1
  real :: Y1
  real :: X2
  real :: Y2
  real :: A
  real :: B
  integer :: KODE
  call SVDFLN_CHECKED(X1,Y1,X2,Y2,A,B,KODE)
  return
end subroutine SVDFLN
