!=======================!
!   dbsqlite : dbsevm   !
!=======================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSEVM_MOD's DBSEVM (MOD11d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine DBSEVM(ITODO,IACTK,IDT,JOSTND)
  use DBSEVM_MOD, only: DBSEVM_CHECKED => DBSEVM
  implicit none
  integer :: ITODO,IACTK,IDT,JOSTND
  call DBSEVM_CHECKED(ITODO,IACTK,IDT,JOSTND)
  return
end subroutine DBSEVM
