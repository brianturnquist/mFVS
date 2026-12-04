!========================!
!   canada/bc : becset   !
!========================!
! CANADA-BC $Id$
! DGF still uses this external contract for its native-size buffers.
! The checked interface has the padded declaration (FOUND_BUGS.md, bug 86).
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
