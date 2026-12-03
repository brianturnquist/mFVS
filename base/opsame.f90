!============================!
!   Compare activity lists   !
!============================!
! BASE $Id$
! External compatibility wrappers for OPSAME_MOD's OPSAME (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPSAME(MAE,MAELNK,IOUT,LDEB)
  use OPSAME_MOD, only: OPSAME_CHECKED => OPSAME
  implicit none
  integer :: MAE
  integer :: MAELNK(2,50)
  integer :: IOUT
  logical :: LDEB
  call OPSAME_CHECKED(MAE,MAELNK,IOUT,LDEB)
  return
end subroutine OPSAME
