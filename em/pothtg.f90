!=================!
!   em : pothtg   !
!=================!
! EM $Id$
! External compatibility wrapper for POTHTG_MOD's POTHTG (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine POTHTG(I,ISPEC,H,SI50,SI100,PHTG,DEBUG)
  use POTHTG_MOD, only: POTHTG_CHECKED => POTHTG
  implicit none
  integer :: I
  integer :: ISPEC
  real :: H
  real :: SI50
  real :: SI100
  real :: PHTG
  logical :: DEBUG
  call POTHTG_CHECKED(I,ISPEC,H,SI50,SI100,PHTG,DEBUG)
  return
end subroutine POTHTG
