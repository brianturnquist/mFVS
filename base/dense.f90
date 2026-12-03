!======================================!
!   Compute stand density statistics   !
!======================================!
! BASE $Id$
! External compatibility wrappers for DENSE_MOD's DENSE (MOD13e). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine DENSE()
  use DENSE_MOD, only: DENSE_CHECKED => DENSE
  implicit none
  call DENSE_CHECKED()
  return
end subroutine DENSE
