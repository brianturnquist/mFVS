!=================================!
!   Stand visualization: SVTRIP   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVTRIP_MOD's SVTRIP (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVTRIP(IBASE,IT1)
  use SVTRIP_MOD, only: SVTRIP_CHECKED => SVTRIP
  implicit none
  integer :: IBASE
  integer :: IT1
  call SVTRIP_CHECKED(IBASE,IT1)
  return
end subroutine SVTRIP
