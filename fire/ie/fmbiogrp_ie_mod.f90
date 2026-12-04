!============================================!
!   IE native Jenkins biomass-group mapping   !
!============================================!
! FIRE-IE $Id$
! IE's grouping of its species for the Jenkins biomass equations used in carbon
! reporting (SP11 + MOD14). Until SP11 + MOD14 this assignment was the FMBIOGRP
! include that the IE manifest selected for the shared FMCBLK_BASE; IE's
! BLKINIT now calls FMBIOGRP_IE right after FMCBLK_BASE, so the shared routine
! no longer depends on the variant. FMCBLK_BASE (fire/base/fmcblk_base_mod.f90)
! lists the group codes. SP07 turned the original DATA statement into this
! assignment of the same values; keep the native species order.
module FMBIOGRP_IE_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_IE
  implicit none
  private
  public :: FMBIOGRP_IE

contains

  subroutine FMBIOGRP_IE
    use FMPROP_MOD, only: BIOGRP
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    BIOGRP(1:MAXSP_TABLE) = [integer :: &
         &4, 1, 2, 3, 3,&
         &1, 4, 5, 3, 4,& ! 10
         &3, 4, 4, 1, 4,&
         &10, 3, 6, 6, 7,& ! 20
         &7, 6, 3]
  end subroutine FMBIOGRP_IE

end module FMBIOGRP_IE_MOD
