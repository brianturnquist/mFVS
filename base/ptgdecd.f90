!==============================!
!   Decode point group names   !
!==============================!
! BASE $Id$
! External compatibility wrappers for PTGDECD_MOD's PTGDECD (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine PTGDECD(POINTNO,KARD,IFLAG)
  use PTGDECD_MOD, only: PTGDECD_CHECKED => PTGDECD
  implicit none
  integer :: POINTNO
  character(len=10) :: KARD
  integer :: IFLAG
  call PTGDECD_CHECKED(POINTNO,KARD,IFLAG)
  return
end subroutine PTGDECD
