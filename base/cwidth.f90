!===============================!
!   Compute tree crown widths   !
!===============================!
! BASE $Id$
! External compatibility wrappers for CWIDTH_MOD's CWIDTH (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine CWIDTH()
  use CWIDTH_MOD, only: CWIDTH_CHECKED => CWIDTH
  implicit none
  call CWIDTH_CHECKED()
  return
end subroutine CWIDTH
