!================================!
!   Decode species group codes   !
!================================!
! BASE $Id$
! External compatibility wrappers for SGDECD_MOD's SGDECD (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SGDECD(ISPC,KARD,IFLAG)
  use SGDECD_MOD, only: SGDECD_CHECKED => SGDECD
  implicit none
  integer :: ISPC
  character(len=10) :: KARD
  integer :: IFLAG
  call SGDECD_CHECKED(ISPC,KARD,IFLAG)
  return
end subroutine SGDECD
