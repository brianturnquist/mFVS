!==================================!
!   Write variant specific state   !
!==================================!
! BASE $Id$
! External compatibility wrappers for VARPUT_MOD's VARPUT and VARCHPUT
! (MOD13g). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.

subroutine VARPUT(WK3,IPNT,ILIMIT,REALS,LOGICS,INTS)
  use VARPUT_MOD, only: VARPUT_CHECKED => VARPUT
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
  call VARPUT_CHECKED(WK3,IPNT,ILIMIT,REALS,LOGICS,INTS)
  return
end subroutine VARPUT

subroutine VARCHPUT(CBUFF,IPNT,LNCBUF)
  use VARPUT_MOD, only: VARCHPUT_CHECKED => VARCHPUT
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT
  integer :: LNCBUF
  call VARCHPUT_CHECKED(CBUFF,IPNT,LNCBUF)
  return
end subroutine VARCHPUT
