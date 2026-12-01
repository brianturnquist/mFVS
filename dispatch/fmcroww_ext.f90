!============================!
!   dispatch : fmcroww_ext   !
!============================!
! DISPATCH $Id$
! External compatibility wrappers for FMCROWW_MOD's FMCROWW (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMCROWW(SPI,D,H,ITRNC,IC,HP,SG,XV)
  use FMCROWW_MOD, only: FMCROWW_CHECKED => FMCROWW
  implicit none
  integer :: SPI
  real :: D
  real :: H
  integer :: ITRNC
  integer :: IC
  real :: HP
  real :: SG
  real :: XV(0:5)
  call FMCROWW_CHECKED(SPI,D,H,ITRNC,IC,HP,SG,XV)
  return
end subroutine FMCROWW
