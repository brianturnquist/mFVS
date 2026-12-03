!=================================!
!   Stand visualization: SVOBOL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVOBOL_MOD's SVOBOL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVOBOL(J,XJ1,YJ1,XJ2,YJ2,K,XK1,YK1,XK2,YK2,XS,YS,KODE)
  use SVOBOL_MOD, only: SVOBOL_CHECKED => SVOBOL
  implicit none
  integer :: J
  real :: XJ1
  real :: YJ1
  real :: XJ2
  real :: YJ2
  integer :: K
  real :: XK1
  real :: YK1
  real :: XK2
  real :: YK2
  real :: XS
  real :: YS
  integer :: KODE
  call SVOBOL_CHECKED(J,XJ1,YJ1,XJ2,YJ2,K,XK1,YK1,XK2,YK2,XS,YS,KODE)
  return
end subroutine SVOBOL
