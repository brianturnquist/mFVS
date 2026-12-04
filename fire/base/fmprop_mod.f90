!=======================!
!   fire/base : fmprop_mod
!=======================!
! Carbon fate of harvest products and species biomass groups (former FMBLK2).
module FMPROP_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: FAPROP, BIOGRP

  !  **FMPROP  FIRE

  !  PURPOSE:
  !     COMMON BLOCK VARIABLES RELATED TO THE FATE OF C IN HARVEST PRODUCTS
  !     INITIALIZED THROUGH DATA STATEMENT IN VARIANT **FMCBLK**

  !     FAPROP(I,J,K,L):
  !       I: 1:2 Region Code (most variants are 1; some have 2,
  !              depending on habitat)
  !       J: 1:101 - Yr 0-100
  !       K: 1:3   - Data; 1=INUSE,2=LANDFILL,3=ENERGY (4=EMITTED defunct)
  !       M: 1:2   - 1=PULP,2=SAWLOG
  !       N: 1:2   - 1=SOFTWOOD, 2=HARDWOOD
  !     BIOGRP(MAXSP): SPECIES GROUPING FOR THE JENKINS EQUATIONS

  ! Variables
  real    :: FAPROP(2,101,3,2,2)
  integer :: BIOGRP(MAXSP)

end module FMPROP_MOD
