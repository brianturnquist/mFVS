!=================!
!   cr : crdecd   !
!=================!
! CR $Id$
! External compatibility wrapper for CRDECD_MOD's CRDECD (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine CRDECD(IHB,CNHB,MAXHB,ARRAY2,KARD2)
  use CRDECD_MOD, only: CRDECD_CHECKED => CRDECD
  implicit none
  integer :: IHB
  character(len=8) :: CNHB(MAXHB)
  integer :: MAXHB
  real :: ARRAY2
  character(len=10) :: KARD2
  call CRDECD_CHECKED(IHB,CNHB,MAXHB,ARRAY2,KARD2)
  return
end subroutine CRDECD
