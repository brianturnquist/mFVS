!============================================!
!   BC native Jenkins biomass-group mapping   !
!============================================!
! FIRE-BC $Id$
! BC's grouping of its species for the Jenkins biomass equations used in carbon
! reporting (SP11 + MOD14). Until SP11 + MOD14 this assignment was the FMBIOGRP
! include that the BC manifest selected for the shared FMCBLK_BASE; BC's
! BLKINIT now calls FMBIOGRP_BC right after FMCBLK_BASE, so the shared routine
! no longer depends on the variant. FMCBLK_BASE (fire/base/fmcblk_base_mod.f90)
! lists the group codes. SP07 turned the original DATA statement into this
! assignment of the same values; keep the native species order.
module FMBIOGRP_BC_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_BC
  implicit none
  private
  public :: FMBIOGRP_BC

contains

  subroutine FMBIOGRP_BC
    use FMPROP_MOD, only: BIOGRP
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    BIOGRP(1:MAXSP_TABLE) = [integer :: &
         &4, 1, 2, 3, 3,&
         &1, 4, 5, 3, 4,& ! 10
         &7, 6, 6, 2, 7]
  end subroutine FMBIOGRP_BC

end module FMBIOGRP_BC_MOD
