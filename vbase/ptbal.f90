!===================!
!   vbase : ptbal   !
!===================!
! VBASE $Id: ptbal.f 2438 2018-07-05 16:54:21Z gedixon $
! External compatibility wrappers for PTBAL_MOD's PTBAL (MOD13c). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine PTBAL()
  use PTBAL_MOD, only: PTBAL_CHECKED => PTBAL
  implicit none
  call PTBAL_CHECKED()
  return
end subroutine PTBAL
