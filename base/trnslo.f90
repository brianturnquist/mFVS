!=========================!
!   Decode slope ratios   !
!=========================!
! BASE $Id$
! External compatibility wrappers for TRNSLO_MOD's TRNSLO (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TRNSLO()
  use TRNSLO_MOD, only: TRNSLO_CHECKED => TRNSLO
  implicit none
  call TRNSLO_CHECKED()
  return
end subroutine TRNSLO
