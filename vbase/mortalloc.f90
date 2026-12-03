!=====================!
!   vbase : mortalloc !
!=====================!
! External compatibility wrappers for MORTALLOC_MOD's MORTALLOC (MOD13c). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.

subroutine MORTALLOC(TOKILL,DEBUG,SUMKIL,PASS1,TEMKIL,JPASS,EFFTR,TEMWK2)
  use MORTALLOC_MOD, only: MORTALLOC_CHECKED => MORTALLOC
  implicit none
  include 'PRGPRM.f90'
  include 'ARRAYS.f90'
  include 'CONTRL.f90'
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  real :: PASS1
  real :: TEMKIL
  integer :: JPASS
  real :: EFFTR(MAXTRE)
  real :: TEMWK2(MAXTRE)
  call MORTALLOC_CHECKED(TOKILL,DEBUG,SUMKIL,PASS1,TEMKIL,JPASS,EFFTR,TEMWK2)
  return
end subroutine MORTALLOC
