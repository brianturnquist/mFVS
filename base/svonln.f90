!=================================!
!   Stand visualization: SVONLN   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVONLN_MOD's SVONLN (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVONLN(X,Y,X1,Y1,X2,Y2,KODE)
  use SVONLN_MOD, only: SVONLN_CHECKED => SVONLN
  implicit none
  real :: X
  real :: Y
  real :: X1
  real :: Y1
  real :: X2
  real :: Y2
  integer :: KODE
  call SVONLN_CHECKED(X,Y,X1,Y1,X2,Y2,KODE)
  return
end subroutine SVONLN
