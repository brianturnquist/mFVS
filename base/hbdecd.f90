!===============================!
!   Decode habitat type codes   !
!===============================!
! BASE $Id$
! External compatibility wrappers for HBDECD_MOD's HBDECD (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine HBDECD(IHB,CNHB,MAXHB,ARRAY2,KARD2)
  use HBDECD_MOD, only: HBDECD_CHECKED => HBDECD
  implicit none
  integer :: IHB
  character(len=8) :: CNHB(MAXHB)
  integer :: MAXHB
  real :: ARRAY2
  character(len=10) :: KARD2
  call HBDECD_CHECKED(IHB,CNHB,MAXHB,ARRAY2,KARD2)
  return
end subroutine HBDECD
