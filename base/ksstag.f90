!===================================!
!   Read structural stage options   !
!===================================!
! BASE $Id$
! External compatibility wrappers for KSSTAG_MOD's KSSTAG (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine KSSTAG(IPRINT,KEYWRD,LNOTBK,ARRAY,LKECHO)
  use KSSTAG_MOD, only: KSSTAG_CHECKED => KSSTAG
  implicit none
  integer :: IPRINT
  character(len=8) :: KEYWRD
  logical :: LNOTBK(12)
  real :: ARRAY(12)
  logical :: LKECHO
  call KSSTAG_CHECKED(IPRINT,KEYWRD,LNOTBK,ARRAY,LKECHO)
  return
end subroutine KSSTAG
