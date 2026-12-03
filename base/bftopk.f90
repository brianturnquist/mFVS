!================================================!
!   Correct board foot volume for damaged tops   !
!================================================!
! BASE $Id$
! External compatibility wrappers for BFTOPK_MOD's BFTOPK (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine BFTOPK(ISPC,D,H,BBFV,LCONE,BARK,VMAX,ITHT)
  use BFTOPK_MOD, only: BFTOPK_CHECKED => BFTOPK
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: BBFV
  logical :: LCONE
  real :: BARK
  real :: VMAX
  integer :: ITHT
  call BFTOPK_CHECKED(ISPC,D,H,BBFV,LCONE,BARK,VMAX,ITHT)
  return
end subroutine BFTOPK
