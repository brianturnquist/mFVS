!=================================!
!   Stand visualization: SVLNOL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVLNOL_MOD's SVLNOL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVLNOL(XJ1,YJ1,XJ2,YJ2,XK1,YK1,XK2,YK2,XS,YS,KODE)
  use SVLNOL_MOD, only: SVLNOL_CHECKED => SVLNOL
  implicit none
  real :: XJ1
  real :: YJ1
  real :: XJ2
  real :: YJ2
  real :: XK1
  real :: YK1
  real :: XK2
  real :: YK2
  real :: XS
  real :: YS
  integer :: KODE
  call SVLNOL_CHECKED(XJ1,YJ1,XJ2,YJ2,XK1,YK1,XK2,YK2,XS,YS,KODE)
  return
end subroutine SVLNOL
