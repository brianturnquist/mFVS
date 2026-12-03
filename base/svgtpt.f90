!=================================!
!   Stand visualization: SVGTPT   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVGTPT_MOD's SVGTPT (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVGTPT(IPGLEM,X1R1,X2R2,Y1A1,Y2A2,X,Y,IMETRIC)
  use SVGTPT_MOD, only: SVGTPT_CHECKED => SVGTPT
  implicit none
  integer :: IPGLEM
  real :: X1R1
  real :: X2R2
  real :: Y1A1
  real :: Y2A2
  real :: X
  real :: Y
  integer :: IMETRIC
  call SVGTPT_CHECKED(IPGLEM,X1R1,X2R2,Y1A1,Y2A2,X,Y,IMETRIC)
  return
end subroutine SVGTPT
