!=====================================!
!   Match stand and activity labels   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for LBTRIM_MOD's LBTRIM (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBTRIM(MAE,MAELNK)
  use LBTRIM_MOD, only: LBTRIM_CHECKED => LBTRIM
  implicit none
  integer :: MAE
  integer :: MAELNK(2,50)
  call LBTRIM_CHECKED(MAE,MAELNK)
  return
end subroutine LBTRIM
