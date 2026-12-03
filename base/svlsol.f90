!=================================!
!   Stand visualization: SVLSOL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVLSOL_MOD's SVLSOL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVLSOL(XJ1,XJ2,XK1,XK2,XS,KODE)
  use SVLSOL_MOD, only: SVLSOL_CHECKED => SVLSOL
  implicit none
  real :: XJ1
  real :: XJ2
  real :: XK1
  real :: XK2
  real :: XS
  integer :: KODE
  call SVLSOL_CHECKED(XJ1,XJ2,XK1,XK2,XS,KODE)
  return
end subroutine SVLSOL
