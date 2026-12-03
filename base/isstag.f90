!================================================!
!   Initialize structural stage classification   !
!================================================!
! BASE $Id$
! External compatibility wrappers for ISSTAG_MOD's ISSTAG and RQSSTG (MOD13e).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.

subroutine ISSTAG()
  use ISSTAG_MOD, only: ISSTAG_CHECKED => ISSTAG
  implicit none
  call ISSTAG_CHECKED()
  return
end subroutine ISSTAG

subroutine RQSSTG(LON,LPRT)
  use ISSTAG_MOD, only: RQSSTG_CHECKED => RQSSTG
  implicit none
  logical :: LON
  logical :: LPRT
  call RQSSTG_CHECKED(LON,LPRT)
  return
end subroutine RQSSTG
