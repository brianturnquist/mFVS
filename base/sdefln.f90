!==================================!
!   Read stand definition labels   !
!==================================!
! BASE $Id$
! External compatibility wrappers for SDEFLN_MOD's SDEFLN (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SDEFLN(LNOTBK,ARRAY,KEYWRD,B0,B1,KARD,IS)
  use SDEFLN_MOD, only: SDEFLN_CHECKED => SDEFLN
  implicit none
  include 'PRGPRM.f90'
  include 'CONTRL.f90'
  include 'PLOT.f90'
  logical :: LNOTBK(12)
  real :: ARRAY(12)
  character(len=8) :: KEYWRD
  real :: B0(MAXSP)
  real :: B1(MAXSP)
  character(len=10) :: KARD(12)
  integer :: IS
  call SDEFLN_CHECKED(LNOTBK,ARRAY,KEYWRD,B0,B1,KARD,IS)
  return
end subroutine SDEFLN
