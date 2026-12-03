!=================================!
!   Read variant specific state   !
!=================================!
! BASE $Id$
! External compatibility wrappers for VARGET_MOD's VARGET and VARCHGET
! (MOD13g). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.

subroutine VARGET(WK3,IPNT,ILIMIT,REALS,LOGICS,INTS)
  use VARGET_MOD, only: VARGET_CHECKED => VARGET
  implicit none
  include 'PRGPRM.f90'
  include 'ESCOMN.f90'
  include 'PLOT.f90'
  include 'VARCOM.f90'
  include 'BCPLOT.f90'
  include 'ESHAP.f90'
  include 'CICOM.f90'
  include 'GGCOM.f90'
  include 'EMCOM.f90'
  include 'KOTCOM.f90'
  include 'ORGANON.f90'
  include 'SNCOM.f90'
  real :: WK3(MAXTRE)
  integer :: IPNT
  integer :: ILIMIT
  real :: REALS(*)
  logical :: LOGICS(*)
  integer :: INTS(*)
  call VARGET_CHECKED(WK3,IPNT,ILIMIT,REALS,LOGICS,INTS)
  return
end subroutine VARGET

subroutine VARCHGET(CBUFF,IPNT,LNCBUF)
  use VARGET_MOD, only: VARCHGET_CHECKED => VARCHGET
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT
  integer :: LNCBUF
  call VARCHGET_CHECKED(CBUFF,IPNT,LNCBUF)
  return
end subroutine VARCHGET
