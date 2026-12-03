!=======================================!
!   Update activity completion status   !
!=======================================!
! BASE $Id$
! External compatibility wrappers for OPDON2_MOD's OPDON2 (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPDON2(IACTK,IDT,IYR1,IYR2,ISQNUM,KODE)
  use OPDON2_MOD, only: OPDON2_CHECKED => OPDON2
  implicit none
  integer :: IACTK
  integer :: IDT
  integer :: IYR1
  integer :: IYR2
  integer :: ISQNUM
  integer :: KODE
  call OPDON2_CHECKED(IACTK,IDT,IYR1,IYR2,ISQNUM,KODE)
  return
end subroutine OPDON2
