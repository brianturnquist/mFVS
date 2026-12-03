!===================!
!   vbase : svout   !
!===================!
! VBASE $Id$
! External compatibility wrappers for SVOUT_MOD's SVOUT (MOD13d). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine SVOUT(IYEAR,IFMCLFG,AMSG)
  use SVOUT_MOD, only: SVOUT_CHECKED => SVOUT
  implicit none
  integer :: IYEAR
  integer :: IFMCLFG
  character(len=*) :: AMSG
  call SVOUT_CHECKED(IYEAR,IFMCLFG,AMSG)
  return
end subroutine SVOUT
