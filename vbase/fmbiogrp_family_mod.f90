!===========================================!
!   Native Jenkins biomass-group mappings   !
!===========================================!
! BC, IE and KT formerly supplied these tables to the shared fire
! initializer as DATA includes. Their BLKINIT routines still set the
! native species groups immediately after FMCBLK_FAMILY, which documents
! the group codes used by the Jenkins equations in carbon reporting.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365. Port changes to the BIOGRP
! DATA in these sources into the corresponding native table (MRG01).
!   FMBIOGRP_BC  canada/fire/bc/fmcblk.f  BC
!   FMBIOGRP_IE  fire/ie/fmcblk.f         IE
!   FMBIOGRP_KT  fire/kt/fmcblk.f         KT
module FMBIOGRP_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_BC, MAXSP_IE, MAXSP_KT
  implicit none
  private
  public :: FMBIOGRP_FAMILY

  ! Keep the original native species order and extent for each table.
  integer, parameter :: FMBIOGRP_BC(MAXSP_BC) = [integer :: &
       &4, 1, 2, 3, 3,&
       &1, 4, 5, 3, 4,& ! 10
       &7, 6, 6, 2, 7]
  integer, parameter :: FMBIOGRP_IE(MAXSP_IE) = [integer :: &
       &4, 1, 2, 3, 3,&
       &1, 4, 5, 3, 4,& ! 10
       &3, 4, 4, 1, 4,&
       &10, 3, 6, 6, 7,& ! 20
       &7, 6, 3]
  integer, parameter :: FMBIOGRP_KT(MAXSP_KT) = [integer :: &
       &4, 1, 2, 3, 3,&
       &1, 4, 5, 3, 4,& ! 10
       &3]

contains

  subroutine FMBIOGRP_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case (CFG_VARIANTCD)
    case ('BC')
      call COPY_GROUPS(FMBIOGRP_BC)
    case ('IE')
      call COPY_GROUPS(FMBIOGRP_IE)
    case ('KT')
      call COPY_GROUPS(FMBIOGRP_KT)
    case default
      call DISPATCH_UNBOUND('FMBIOGRP_FAMILY')
    end select

  contains

    subroutine COPY_GROUPS(TABLE)
      use FMPROP_MOD, only: BIOGRP
      implicit none
      integer, intent(in) :: TABLE(:)

      ! The owning array has room for every variant. The original
      ! initializers assigned only the native prefix of that storage.
      BIOGRP(1:size(TABLE)) = TABLE
    end subroutine COPY_GROUPS

  end subroutine FMBIOGRP_FAMILY

end module FMBIOGRP_FAMILY_MOD
