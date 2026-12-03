!=============================================!
!   Compute residual diameter class targets   !
!=============================================!
! BASE $Id$
! External compatibility wrappers for CUTQFA_MOD's CUTQFA and CYCQFA (MOD13e).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.

subroutine CUTQFA(VALMIN,VALMAX,ISPCUT,LZEIDE,ICFLAG,CTPA,CBA,CSDI,QFATAR,QFAC,DIACW,JOSTND1, &
     & DEBUG1,LDELQFA,LQFA)
  use CUTQFA_MOD, only: CUTQFA_CHECKED => CUTQFA
  implicit none
  real :: VALMIN
  real :: VALMAX
  integer :: ISPCUT
  logical :: LZEIDE
  integer :: ICFLAG
  real :: CTPA
  real :: CBA
  real :: CSDI
  integer :: QFATAR
  real :: QFAC
  real :: DIACW
  integer :: JOSTND1
  logical :: DEBUG1
  logical :: LDELQFA
  logical :: LQFA
  call CUTQFA_CHECKED(VALMIN,VALMAX,ISPCUT,LZEIDE,ICFLAG,CTPA,CBA,CSDI,QFATAR,QFAC,DIACW,JOSTND1,&
     &DEBUG1,LDELQFA,LQFA)
  return
end subroutine CUTQFA

subroutine CYCQFA(VALMIN,VALMAX,CTPA,CBA,CSDI,QFATAR,DIACW,ICFLAG,JOSTND1,DEBUG1,LQFA)
  use CUTQFA_MOD, only: CYCQFA_CHECKED => CYCQFA
  implicit none
  real :: VALMIN
  real :: VALMAX
  real :: CTPA
  real :: CBA
  real :: CSDI
  integer :: QFATAR
  real :: DIACW
  integer :: ICFLAG
  integer :: JOSTND1
  logical :: DEBUG1
  logical :: LQFA
  call CYCQFA_CHECKED(VALMIN,VALMAX,CTPA,CBA,CSDI,QFATAR,DIACW,ICFLAG,JOSTND1,DEBUG1,LQFA)
  return
end subroutine CYCQFA
