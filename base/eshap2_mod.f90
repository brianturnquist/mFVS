!=======================!
!   base : eshap2_mod
!=======================!
! Regeneration model plot probabilities and stored plot values.
module ESHAP2_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: NSTORE, ESB1, PLPROB, PNN, PROB1, SUMPRB, XSTORE, ESB1_INT, PNN_INT, PROB1_INT, SUMPRB_INT

  !     BE SURE TO INCLUDE PRGPRM.F77 BEFORE ESHAP2.
  !     USED IN ESCPRS, ESFLTR, ESIN, ESINIT, ESNUTR, ESOUT, ESBLKD,
  !     ESPLT1, ESPLT2, ESTAB, ESPADV, ESPSUB, ESPXCS, ESUCKR, & ESTUMP.

  ! Variables
  integer :: NSTORE(MAXPLT)

  real    :: ESB1(MAXPLT),PLPROB(MAXPLT),PNN(MAXPLT),PROB1(MAXPLT),SUMPRB,XSTORE(MAXPLT)

  !  VARIABLE DEFINITIONS:

  !    ESB1 --
  !  NSTORE --
  !  PLPROB --
  !     PNN --
  !   PROB1 --
  !  SUMPRB --
  !  XSTORE --

  ! Integer views of three plot arrays and SUMPRB, formerly local EQUIVALENCE
  ! statements in ESIN, ESINIT, ESPLT1 and ESPLT2, which import them under
  ! their former local names. Each view shares its real variable's storage.
  integer :: ESB1_INT(MAXPLT),PNN_INT(MAXPLT),PROB1_INT(MAXPLT),SUMPRB_INT
  equivalence (ESB1_INT,ESB1),(PNN_INT,PNN),(PROB1_INT,PROB1),(SUMPRB_INT,SUMPRB)
end module ESHAP2_MOD
