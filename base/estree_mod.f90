!=======================!
!   base : estree_mod
!=======================!
! Year when mortality may begin on regenerated trees.
module ESTREE_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: IESTAT

  ! Variables
  integer :: IESTAT(MAXTRE)

  !  VARIABLE DEFINITIONS:

  !  IESTAT -- ARRAY HOLDING THE YEAR WHEN MORTALITY CAN BEGIN ON TREES
  !            REGENERATED IN **ESTAB**; REGEN-SIZE TREES ARE ALSO FLAGGED
  !            IN **ESFLTR**
end module ESTREE_MOD
