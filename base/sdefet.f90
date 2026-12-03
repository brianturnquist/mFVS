!===================================!
!   Read stand definition options   !
!===================================!
! BASE $Id$
! External compatibility wrappers for SDEFET_MOD's SDEFET (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SDEFET(LNOTBK,ARRAY,KEYWRD,LOPEVN,IACTK,KARD,IPRMPT)
  use SDEFET_MOD, only: SDEFET_CHECKED => SDEFET
  implicit none
  logical :: LNOTBK(12)
  real :: ARRAY(12)
  character(len=8) :: KEYWRD
  logical :: LOPEVN
  integer :: IACTK
  character(len=10) :: KARD(12)
  integer :: IPRMPT
  call SDEFET_CHECKED(LNOTBK,ARRAY,KEYWRD,LOPEVN,IACTK,KARD,IPRMPT)
  return
end subroutine SDEFET
