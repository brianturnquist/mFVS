!====================!
!   vbase : prtexm   !
!====================!
! VBASE $Id: prtexm.f 2438 2018-07-05 16:54:21Z gedixon $
! External compatibility wrappers for PRTEXM_MOD's PRTEXM (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine PRTEXM(INPUT,IPRINT,ITITLE)
  use PRTEXM_MOD, only: PRTEXM_CHECKED => PRTEXM
  implicit none
  integer :: INPUT
  integer :: IPRINT
  character(len=72) :: ITITLE
  call PRTEXM_CHECKED(INPUT,IPRINT,ITITLE)
  return
end subroutine PRTEXM
