!=================================!
!   Stand visualization: SVLCOL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVLCOL_MOD's SVLCOL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVLCOL(X,Y,R,X1,Y1,X2,Y2,KODE)
  use SVLCOL_MOD, only: SVLCOL_CHECKED => SVLCOL
  implicit none
  real :: X
  real :: Y
  real :: R
  real :: X1
  real :: Y1
  real :: X2
  real :: Y2
  integer :: KODE
  call SVLCOL_CHECKED(X,Y,R,X1,Y1,X2,Y2,KODE)
  return
end subroutine SVLCOL
