!============================!
!   Read tree damage codes   !
!============================!
! BASE $Id$
! External compatibility wrappers for DAMCDS_MOD's DAMCDS (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DAMCDS(II,ICODES)
  use DAMCDS_MOD, only: DAMCDS_CHECKED => DAMCDS
  implicit none
  integer :: II
  integer :: ICODES(6)
  call DAMCDS_CHECKED(II,ICODES)
  return
end subroutine DAMCDS
