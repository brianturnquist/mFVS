!==================================!
!   Realign tree record pointers   !
!==================================!
! BASE $Id$
! External compatibility wrappers for REASS_MOD's REASS (MOD13e). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine REASS()
  use REASS_MOD, only: REASS_CHECKED => REASS
  implicit none
  call REASS_CHECKED()
  return
end subroutine REASS
