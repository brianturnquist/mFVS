!=============================!
!   canada/newmist : dmtreg   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrappers for DMTREG_MOD's DMTREG and DMHTWT (SP08 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine DMTREG()
  use DMTREG_MOD, only: DMTREG_CHECKED => DMTREG
  implicit none
  call DMTREG_CHECKED()
  return
end subroutine DMTREG

function DMHTWT(V,R,S,UHT,LHT)
  use DMTREG_MOD, only: DMHTWT_CHECKED => DMHTWT
  implicit none
  integer :: V
  integer :: R
  integer :: S
  integer :: UHT
  integer :: LHT
  real :: DMHTWT
  DMHTWT = DMHTWT_CHECKED(V,R,S,UHT,LHT)
  return
end function DMHTWT
