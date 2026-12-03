!=================================!
!   Stand visualization: SVCROL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVCROL_MOD's SVCROL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVCROL(X1,Y1,R1,X2,Y2,R2,KODE)
  use SVCROL_MOD, only: SVCROL_CHECKED => SVCROL
  implicit none
  real :: X1
  real :: Y1
  real :: R1
  real :: X2
  real :: Y2
  real :: R2
  integer :: KODE
  call SVCROL_CHECKED(X1,Y1,R1,X2,Y2,R2,KODE)
  return
end subroutine SVCROL
