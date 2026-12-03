!=========================================!
!   Partition tree records into triples   !
!=========================================!
! BASE $Id$
! External compatibility wrappers for TRIPLE_MOD's TRIPLE (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TRIPLE()
  use TRIPLE_MOD, only: TRIPLE_CHECKED => TRIPLE
  implicit none
  call TRIPLE_CHECKED()
  return
end subroutine TRIPLE
