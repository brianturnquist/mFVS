!===============================!
!   base : sumtab_mod
!===============================!
! Summary accumulators and cycle history, updated by the existing report routines.
module SUMTAB_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: MAIFLG, NEWSTD, IBTAVH, IBTCCF, IOLDBA, ISDI, ISDIAT, AGELST, TOTREM, BCYMAI, &
       &QDBHAT, QSDBT

  ! Variables
  integer :: MAIFLG,NEWSTD

  integer :: IBTAVH(MAXCY1),IBTCCF(MAXCY1),IOLDBA(MAXCY1),ISDI(MAXCY1),ISDIAT(MAXCY1)

  real    :: AGELST,TOTREM

  real    :: BCYMAI(MAXCY1),QDBHAT(MAXCY1),QSDBT(MAXCY1)

  !  VARIABLE DEFINITIONS:

  !  AGELST =
  !  BCYMAI =
  !  IBTAVH =
  !  IBTCCF =
  !  IOLDBA =
  !    ISDI =
  !  ISDIAT =
  !  MAIFLG =
  !  NEWSTD =
  !  QDBHAT =
  !   QSDBT =
  !  TOTREM =
end module SUMTAB_MOD
