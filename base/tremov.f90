!=======================!
!   Move tree records   !
!=======================!
! BASE $Id$
! External compatibility wrappers for TREMOV_MOD's TREMOV (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TREMOV(IREC1,IREC2)
  use TREMOV_MOD, only: TREMOV_CHECKED => TREMOV
  implicit none
  integer :: IREC1
  integer :: IREC2
  call TREMOV_CHECKED(IREC1,IREC2)
  return
end subroutine TREMOV
