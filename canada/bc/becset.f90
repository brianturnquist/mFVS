!========================!
!   canada/bc : becset   !
!========================!
! CANADA-BC $Id$
! External compatibility wrappers for BECSET_MOD's BECSET, SEILTDG, SEISTHG,
! SEILTHG, SEIMORT (MOD12f). They keep the legacy external symbol and argument
! types for any caller not using the module.
subroutine BECSET()
  use BECSET_MOD, only: BECSET_CHECKED => BECSET
  implicit none
  call BECSET_CHECKED()
  return
end subroutine BECSET
subroutine SEILTDG(XBEC0,XBEC1,XBEC2,XBEC3,XBEC4,XBEC5,XBEC6,XBEC7,LBEC8)
  use BECSET_MOD, only: SEILTDG_CHECKED => SEILTDG
  implicit none
  include 'PRGPRM.f90'
  real :: XBEC0(3)
  real :: XBEC1(MAXSP)
  real :: XBEC2(MAXSP)
  real :: XBEC3(MAXSP)
  real :: XBEC4(MAXSP)
  real :: XBEC5(MAXSP)
  real :: XBEC6(MAXSP)
  real :: XBEC7(MAXSP)
  logical :: LBEC8(MAXSP)
  call SEILTDG_CHECKED(XBEC0,XBEC1,XBEC2,XBEC3,XBEC4,XBEC5,XBEC6,XBEC7,LBEC8)
  return
end subroutine SEILTDG
subroutine SEISTHG(ISP1,X01,X11,X21,X31,X41,X51,X61,LOK1)
  use BECSET_MOD, only: SEISTHG_CHECKED => SEISTHG
  implicit none
  integer :: ISP1
  real :: X01
  real :: X11
  real :: X21
  real :: X31
  real :: X41
  real :: X51
  real :: X61
  logical :: LOK1
  call SEISTHG_CHECKED(ISP1,X01,X11,X21,X31,X41,X51,X61,LOK1)
  return
end subroutine SEISTHG
subroutine SEILTHG(ISP2,XHT22,X02)
  use BECSET_MOD, only: SEILTHG_CHECKED => SEILTHG
  implicit none
  integer :: ISP2
  real :: XHT22
  real :: X02
  call SEILTHG_CHECKED(ISP2,XHT22,X02)
  return
end subroutine SEILTHG
subroutine SEIMORT(ISP3,XDIA3,X03)
  use BECSET_MOD, only: SEIMORT_CHECKED => SEIMORT
  implicit none
  integer :: ISP3
  real :: XDIA3
  real :: X03
  call SEIMORT_CHECKED(ISP3,XDIA3,X03)
  return
end subroutine SEIMORT
