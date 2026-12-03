!==========================!
!   Decode species codes   !
!==========================!
! BASE $Id$
! External compatibility wrappers for SPDECD_MOD's SPDECD (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SPDECD(IPOS,ISP,CNSP,JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
  use SPDECD_MOD, only: SPDECD_CHECKED => SPDECD
  implicit none
  include 'PRGPRM.f90'
  include 'PLOT.f90'
  integer :: IPOS
  integer :: ISP
  character(len=4) :: CNSP(MAXSP)
  integer :: JOSTND
  integer :: IRECNT
  character(len=8) :: KEYWRD
  real :: ARRAY(12)
  character(len=10) :: KARD(12)
  call SPDECD_CHECKED(IPOS,ISP,CNSP,JOSTND,IRECNT,KEYWRD,ARRAY,KARD)
  return
end subroutine SPDECD
