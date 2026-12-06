!===========================================!
!   Initialize native mistletoe parameters   !
!===========================================!
! Each table follows its original species numbers. CR has a separate
! initialization routine for its configurable mistletoe model types.
! BC does not write HGPDMR. CA, OC and WS retain the effective defaults
! of their original DATA statements, including bug 4.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
! Compare the shared CA and PN data with mistoe/misintoc.f and
! mistoe/misintop.f when porting a change for OC or OP.
!   MISINT_*_AK  mistoe/misintak.f      AK
!   MISINT_*_BC  mistoe/misintbc.f      BC
!   MISINT_*_BM  mistoe/misintbm.f      BM
!   MISINT_*_CA  mistoe/misintca.f      CA, OC
!   MISINT_*_CI  mistoe/misintci.f      CI
!   MISINT_*_EC  mistoe/misintec.f      EC
!   MISINT_*_EM  mistoe/misintem.f      EM
!   MISINT_*_IE  mistoe/misintie.f      IE
!   MISINT_*_KT  mistoe/misintkt.f      KT
!   MISINT_*_NC  mistoe/misintnc.f      NC
!   MISINT_*_PN  mistoe/misintpn.f      OP, PN
!   MISINT_*_SO  mistoe/misintso.f      SO
!   MISINT_*_TT  mistoe/misinttt.f      TT
!   MISINT_*_UT  mistoe/misintut.f      UT
!   MISINT_*_WC  mistoe/misintwc.f      WC
!   MISINT_*_WS  mistoe/misintws.f      WS
module MISINT_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_AK, MAXSP_BC, MAXSP_BM, MAXSP_CA, MAXSP_CI, &
       &MAXSP_EC, MAXSP_EM, MAXSP_IE, MAXSP_KT, MAXSP_NC, &
       &MAXSP_PN, MAXSP_SO, MAXSP_TT, MAXSP_UT, MAXSP_WC, &
       &MAXSP_WS
  implicit none
  private
  public :: MISINT_FAMILY

  !-----------------------------------------------------------------------
  ! AK: formerly MISINT_AK (mistoe/misint_ak_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the (Alaska) version.
  !  Host species are: SF, AF, LP, WH, MH and set based on:
  !  Forest Health Protection, Alaska Region, USDA Forest Service.
  !     April 2019. Pocket Guide for the Identification of Common Forest
  !     Diseases and Insects in Alaska Forest Service Alaska Region
  !  Hennon, Paul E.; Beatty, Jerome S.; Hildebrand, Diane. January 2001.
  !      Forest Insect and Disease Leaflet. Hemlock Dwarf Mistletoe
  ! Prepared for 23 species AK variant by Lance David 06/03/2019
  ! SPECIES LIST FOR ALASKA VARIANT.
  !     Mistletoe
  !       Host
  ! Number --  Code  Common Name         FIA  PLANTS Scientific Name
  !   1    dm  SF   Pacific silver fir  011  ABAM   Abies amabilis
  !   2    dm  AF   subalpine fir       019  ABLA   Abies lasiocarpa
  !   3        YC   Alaska cedar        042  CANO9  Callitropsis nootkatensis
  !   4        TA   tamarack            071  LALA   Larix laricina
  !   5        WS   white spruce        094  PIGL   Picea glauca
  !   6        LS   Lutz�s spruce            PILU   Picea lutzii
  !   7        BE   black spruce        095  PIMA   Picea mariana
  !   8        SS   Sitka spruce        098  PISI   Picea sitchensis
  !   9    dm  LP   lodgepole pine      108  PICO   Pinus contorta
  !  10        RC   western redcedar    242  THPL   Thuja plicata
  !  11    dm  WH   western hemlock     263  TSHE   Tsuga heterophylla
  !  12    dm  MH   mountain hemlock    264  TSME   Tsuga mertensiana
  !  13        OS   other softwoods     298  2TN
  !  14        AD   alder species       350  ALNUS  Alnus species
  !  15        RA   red alder           351  ALRU2  Alnus rubra
  !  16        PB   paper birch         375  BEPA   Betula papyrifera
  !  17        AB   Alaska birch        376  BENE4  Betula neoalaskana
  !  18        BA   balsam poplar       741  POBA2  Populus balsamifera
  !  19        AS   quaking aspen       746  POTR5  Populus tremuloides
  !  20        CW   black cottonwood    747  POBAT  Populus trichocarpa
  !  21        WI   willow species      920  SALIX  Salix species
  !  22        SU   Scouler�s willow    928  SASC   Salix scouleriana
  !  23        OH   other hardwoods     998  2TB
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     AHGP:   Array of HGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     HGPDMR: From MISCOM; height growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_AK(MAXSP_AK) = [character(len=2) :: &
       &'SF', &
       &'AF', &
       &'YC', &
       &'TA', &
       &'WS', &
       &'LS', &
       &'BE', &
       &'SS', &
       &'LP', &
       &'RC', &
       &'WH', &
       &'MH', &
       &'OS', &
       &'AD', &
       &'RA', &
       &'PB', &
       &'AB', &
       &'BA', &
       &'AS', &
       &'CW', &
       &'WI', &
       &'SU', &
       &'OH']

  integer, parameter :: MISINT_AFIT_AK(MAXSP_AK) = [integer :: &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_AK(MAXSP_AK,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_AK]))

  real, parameter :: MISINT_AHGP_AK(MAXSP_AK,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_AK]))

  real, parameter :: MISINT_APMC_AK(MAXSP_AK,3) = transpose(reshape([real :: &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_AK]))
  character(len=*), parameter :: MISINT_FORMAT_AK = "(' Begin/end MISINTAK: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! BC: formerly MISINT_BC (mistoe/misint_bc_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Inland Empire (N. Idaho) version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     07-OCT-2005 Lance R. David (FHTET)
  !       Corrected specie codes to match specie codes in FVS.

  character(len=2), parameter :: MISINT_ACSP_BC(MAXSP_BC) = [character(len=2) :: &
       &'PW', &
       &'LW', &
       &'FD', &
       &'BG', &
       &'HW', &
       &'CW', &
       &'PL', &
       &'SE', &
       &'BL', &
       &'PY', &
       &'EP', &
       &'AT', &
       &'AC', &
       &'OC', &
       &'OH']

  integer, parameter :: MISINT_AFIT_BC(MAXSP_BC) = [integer :: &
       &0, &
       &1, &
       &1, &
       &0, &
       &1, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0]

  real, parameter :: MISINT_ADGP_BC(MAXSP_BC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! PW
       &1.0, .94, .92, .88, .84, .58, .54, & ! LW
       &1.0, .98, .97, .85, .80, .52, .44, & ! FD
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! BG
       &1.0, 1.0, 1.0, 1.0, .82, .82, .82, & ! HW
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! CW
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! PL
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! SE
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! BL
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! PY
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! EP
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! AT
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! AC
       &1.0, .98, .97, .85, .80, .52, .44, & ! OC=FD
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_BC])) ! OH

  real, parameter :: MISINT_APMC_BC(MAXSP_BC,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, & ! PW
       &0.01319, -0.01627, 0.00822, & ! LW
       &0.01319, -0.01627, 0.00822, & ! FD
       &0.0, 0.0, 0.0, & ! BG
       &0.00681, -0.00580, 0.00935, & ! HW
       &0.0, 0.0, 0.0, & ! CW
       &0.00112, 0.02170, -0.00171, & ! PL
       &0.0, 0.0, 0.0, & ! SE
       &0.0, 0.0, 0.0, & ! BL
       &0.00681, -0.00580, 0.00935, & ! PY
       &0.0, 0.0, 0.0, & ! EP
       &0.0, 0.0, 0.0, & ! AT
       &0.0, 0.0, 0.0, & ! AC
       &0.01319, -0.01627, 0.00822, & ! OC=FD
       &0.0, 0.0, 0.0], [3,MAXSP_BC])) ! OH
  character(len=*), parameter :: MISINT_FORMAT_BC = "(' Begin/end MISINTIB: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! BM: formerly MISINT_BM (mistoe/misint_bm_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Blue Mountain version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPDMR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     03/01/95 - Lance R. David (MAG)
  !                Exception values for growth modification replaced by
  !                values described in the Interim Dwarf Mistletoe Impact
  !                Modeling System Users Guide and Reference Manual.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_BM(MAXSP_BM) = [character(len=2) :: &
       &'WP', &
       &'WL', &
       &'DF', &
       &'GF', &
       &'MH', &
       &'WJ', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'WB', &
       &'LM', &
       &'PY', &
       &'YC', &
       &'AS', &
       &'CW', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_BM(MAXSP_BM) = [integer :: &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_BM(MAXSP_BM,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, .94, .92, .88, .84, .58, .54, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_BM]))

  real, parameter :: MISINT_AHGP_BM(MAXSP_BM,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_BM]))

  real, parameter :: MISINT_APMC_BM(MAXSP_BM,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, &
       &0.01319, -0.01627, 0.00822, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00681, -0.00580, 0.00935, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_BM]))
  character(len=*), parameter :: MISINT_FORMAT_BM = "(' Begin/end MISINTBM: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! CA: formerly MISINT_CA (mistoe/misint_ca_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Inland California / Southern
  !  Cascades version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     03/21/97 Julie C. Williams-Cipriani (FHTET-FC)
  !       Initial version.
  !     18-OCT-2005 Lance R. David (FHTET)
  !       Corrected specie codes to match specie codes in FVS.
  !     21-APR-2009 Lance R. David (FMSC)
  !       Specie code JU change to WJ.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_CA(MAXSP_CA) = [character(len=2) :: &
       &'PC', &
       &'IC', &
       &'RC', &
       &'WF', &
       &'RF', &
       &'SH', &
       &'DF', &
       &'WH', &
       &'MH', &
       &'WB', &
       &'KP', &
       &'LP', &
       &'CP', &
       &'LM', &
       &'JP', &
       &'SP', &
       &'WP', &
       &'PP', &
       &'MP', &
       &'GP', &
       &'WJ', &
       &'BR', &
       &'GS', &
       &'PY', &
       &'OS', &
       &'LO', &
       &'CY', &
       &'BL', &
       &'EO', &
       &'WO', &
       &'BO', &
       &'VO', &
       &'IO', &
       &'BM', &
       &'BU', &
       &'RA', &
       &'MA', &
       &'GC', &
       &'DG', &
       &'FL', &
       &'WN', &
       &'TO', &
       &'SY', &
       &'AS', &
       &'CW', &
       &'WI', &
       &'CN', &
       &'CL', &
       &'OH', &
       &'RW']

  integer, parameter :: MISINT_AFIT_CA(MAXSP_CA) = [integer :: &
       &0, &
       &0, &
       &0, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_CA(MAXSP_CA,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .93, .93, .93, .93, &
       &1.0, 1.0, 1.0, .93, .93, .93, .93, &
       &1.0, 1.0, 1.0, .93, .93, .93, .93, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, .72, .72, .72, .72, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, .96, .96, .96, .96, .96, .96, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_CA]))

  real, parameter :: MISINT_AHGP_CA(MAXSP_CA,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       ! Bug 4: no original AHGP initialization from this row onward.
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], [7,MAXSP_CA]))

  real, parameter :: MISINT_APMC_CA(MAXSP_CA,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.01319, -0.01627, 0.00822, &
       &0.00681, -0.00580, 0.00935, &
       &0.00681, -0.00580, 0.00935, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_CA]))

  ! Bug 4: these repeated ADGP statements were ignored by the original
  ! gfortran build. Their literals are retained here for upstream review.
  ! data ((ADGP(I,J),J = 1,7),I = 11,20)&
  ! &/1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
  ! &1.0, 1.0, 1.0, .98, .86, .73, .50,&
  ! &1.0, 1.0, 1.0, .72, .72, .72, .72,&
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,&
  ! &1.0, .96, .96, .96, .96, .96, .96,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/
  ! data ((ADGP(I,J),J = 1,7),I = 21,30)&
  ! &/1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/
  ! data ((ADGP(I,J),J = 1,7),I = 31,40)&
  ! &/1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/
  ! data ((ADGP(I,J),J = 1,7),I = 41,MAXSP_TABLE)&
  ! &/1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/
  ! !.... Height growth potential rates
  ! !....
  ! !.... Using Douglas-fir height growth impact values described in:
  ! !....
  ! !.... Marshall, Katy 2007. Permanent plots for measuring spread and
  ! !.... impact of Douglas-fir dwarf mistletoe in the Southern Oregon
  ! !.... Cascades, Pacific Northwest Region: Results of the ten year
  ! !.... remeasurement. USDA Forest Service, Pacific Northwest Region,
  ! !.... Southwest Oregon Forest Insect and Disease Service Center,
  ! !.... Central Point, Oregon. SWOFIDSC-07-04. 34 pp.
  ! !....
  ! !.... Default values for DF in this table would be:
  ! !.... &   1.0,1.0,1.0,.95,.65,.50,.10,
  ! !.... So that impacts are not unknowingly applied to projections,
  ! !.... the values must be supplied with the MistHMod keyword.
  ! !.... when appropriat default values are developed, they will be
  ! !.... set here.
  ! data ((ADGP(I,J),J = 1,7),I = 11,20)&
  ! &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/
  ! data ((ADGP(I,J),J = 1,7),I = 21,30)&
  ! &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/
  ! data ((ADGP(I,J),J = 1,7),I = 31,40)&
  ! &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/
  ! data ((ADGP(I,J),J = 1,7),I = 41,MAXSP_TABLE)&
  ! &/1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/
  ! !.... Mortality coefficients
  character(len=*), parameter :: MISINT_FORMAT_CA = "(' Begin/end MISINTWC: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! CI: formerly MISINT_CI (mistoe/misint_ci_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !  Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Central Idaho version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.
  !  Variable declarations.
  !     SPECIES LIST FOR CENTRAL IDAHO VARIANT.
  !     1 = WESTERN WHITE PINE (WP)          PINUS MONTICOLA
  !     2 = WESTERN LARCH (WL)               LARIX OCCIDENTALIS
  !     3 = DOUGLAS-FIR (DF)                 PSEUDOTSUGA MENZIESII
  !     4 = GRAND FIR (GF)                   ABIES GRANDIS
  !     5 = WESTERN HEMLOCK (WH)             TSUGA HETEROPHYLLA
  !     6 = WESTERN REDCEDAR (RC)            THUJA PLICATA
  !     7 = LODGEPOLE PINE (LP)              PINUS CONTORTA
  !     8 = ENGLEMANN SPRUCE (ES)            PICEA ENGELMANNII
  !     9 = SUBALPINE FIR (AF)               ABIES LASIOCARPA
  !    10 = PONDEROSA PINE (PP)              PINUS PONDEROSA
  !    11 = WHITEBARK PINE (WB)              PINUS ALBICAULIS
  !    12 = PACIFIC YEW (PY)                 TAXUS BREVIFOLIA
  !    13 = QUAKING ASPEN (AS)               POPULUS TREMULOIDES
  !    14 = WESTERN JUNIPER (WJ)             JUNIPERUS OCCIDENTALIS
  !    15 = CURLLEAF MOUNTAIN-MAHOGANY (MC)  CERCOCARPUS LEDIFOLIUS
  !    16 = LIMBER PINE (LM)                 PINUS FLEXILIS
  !    17 = BLACK COTTONWOOD (CW)            POPULUS BALSAMIFERA VAR. TRICHOCARPA
  !    18 = OTHER SOFTWOODS (OS)
  !    19 = OTHER HARDWOODS (OH)
  !  SURROGATE EQUATION ASSIGNMENT:
  !  FROM THE IE VARIANT:
  !      USE 17(PY) FOR 12(PY)             (IE17 IS REALLY TT2=LM)
  !      USE 18(AS) FOR 13(AS)             (IE18 IS REALLY UT6=AS)
  !      USE 13(LM) FOR 11(WB) AND 16(LM)  (IE13 IS REALLY TT2=LM)
  !      USE 19(CO) FOR 17(CW) AND 19(OH)  (IE19 IS REALLY CR38=OH)
  !  FROM THE UT VARIANT:
  !      USE 12(WJ) FOR 14(WJ)
  !      USE 20(MC) FOR 15(MC)             (UT20 = SO30=MC, WHICH IS
  !                                                  REALLY WC39=OT)
  !  Data statements.
  !  Species character representations

  character(len=2), parameter :: MISINT_ACSP_CI(MAXSP_CI) = [character(len=2) :: &
       &'WP', &
       &'WL', &
       &'DF', &
       &'GF', &
       &'WH', &
       &'RC', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'WB', &
       &'PY', &
       &'AS', &
       &'WJ', &
       &'MC', &
       &'LM', &
       &'CW', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_CI(MAXSP_CI) = [integer :: &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_CI(MAXSP_CI,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, .94, .92, .88, .84, .58, .54, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_CI]))

  real, parameter :: MISINT_APMC_CI(MAXSP_CI,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, &
       &0.01319, -0.01627, 0.00822, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.00681, -0.00580, 0.00935, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_CI]))

  real, parameter :: MISINT_AHGP_CI(MAXSP_CI,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_CI]))
  character(len=*), parameter :: MISINT_FORMAT_CI = "(' Begin/end MISINTCI: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! EC: formerly MISINT_EC (mistoe/misint_ec_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the East Cascades version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     03/01/95 - Lance R. David (MAG)
  !                Exception values for growth modification replaced by
  !                values described in the Interim Dwarf Mistletoe Impact
  !                Modeling System Users Guide and Reference Manual.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.
  !  01-JAN-2012 Gary Dixon (FMSC)
  !    Expanded arrays to accomodate 32 species
  !    Formatted routine to comply with standard FVS coding practices
  !  Variable declarations.
  !  Data statements.
  !  Species character representations

  character(len=2), parameter :: MISINT_ACSP_EC(MAXSP_EC) = [character(len=2) :: &
       &'WP', &
       &'WL', &
       &'DF', &
       &'SF', &
       &'RC', &
       &'GF', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'WH', &
       &'MH', &
       &'PY', &
       &'WB', &
       &'NF', &
       &'WF', &
       &'LL', &
       &'YC', &
       &'WJ', &
       &'BM', &
       &'VN', &
       &'RA', &
       &'PB', &
       &'GC', &
       &'DG', &
       &'AS', &
       &'CW', &
       &'WO', &
       &'PL', &
       &'WI', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_EC(MAXSP_EC) = [integer :: &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &1, &
       &0, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_EC(MAXSP_EC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, .94, .92, .88, .84, .58, .54, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_EC]))

  real, parameter :: MISINT_AHGP_EC(MAXSP_EC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_EC]))

  real, parameter :: MISINT_APMC_EC(MAXSP_EC,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, &
       &0.01319, -0.01627, 0.00822, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.00681, -0.00580, 0.00935, &
       &0.00681, -0.00580, 0.00935, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_EC]))
  character(len=*), parameter :: MISINT_FORMAT_EC = "(' Begin/end MISINTEC: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! EM: formerly MISINT_EM (mistoe/misint_em_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Eastern Montana version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     03/01/95 Lance R. David (MAG)
  !        Exception values for growth modification replaced by
  !        values described in the Interim Dwarf Mistletoe Impact
  !        Modeling System Users Guide and Reference Manual.
  !     11-OCT-2005 Lance R. David (FHTET)
  !        Changed species list and abbreviations to match
  !        current FVS EM variant.
  !     17-FEB-2009 Gary Dixon (FMSC)
  !        Upgraded to work with the 19 species version of the EM variant.
  !        Incorporated MAXSP variable replacing the hardcoded 11.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_EM(MAXSP_EM) = [character(len=2) :: &
       &'WB', &
       &'WL', &
       &'DF', &
       &'LM', &
       &'LL', &
       &'RM', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'GA', &
       &'AS', &
       &'CW', &
       &'BA', &
       &'PW', &
       &'NC', &
       &'PB', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_EM(MAXSP_EM) = [integer :: &
       &1, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_EM(MAXSP_EM,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_EM]))

  real, parameter :: MISINT_AHGP_EM(MAXSP_EM,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_EM]))

  real, parameter :: MISINT_APMC_EM(MAXSP_EM,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.01319, -0.01627, 0.00822, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_EM]))
  character(len=*), parameter :: MISINT_FORMAT_EM = "(' Begin/end MISINTEM: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! IE: formerly MISINT_IE (mistoe/misint_ie_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Interior Empire (NI, KT and EM).
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !  02-MAY-2003 - Lance R. David (FHTET)
  !     This routine created based on previously coded variant
  !     routines and the Interim Dwarf Mistletoe Impact
  !     Modeling System Users Guide and Reference Manual.
  !  06-OCT-2005 - Lance R. David (FHTET)
  !     LM species host flag (AFIT(13)) set to 1.
  !  04-APR-2009 - Lance R. David (FMSC)
  !     Changed species code JU to RM (Rocky Mountain Juniper)
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_IE(MAXSP_IE) = [character(len=2) :: &
       &'WP', &
       &'WL', &
       &'DF', &
       &'GF', &
       &'WH', &
       &'RC', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'MH', &
       &'WB', &
       &'LM', &
       &'LL', &
       &'PI', &
       &'RM', &
       &'PY', &
       &'AS', &
       &'CO', &
       &'MM', &
       &'PB', &
       &'OH', &
       &'OS']

  integer, parameter :: MISINT_AFIT_IE(MAXSP_IE) = [integer :: &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_IE(MAXSP_IE,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, .94, .92, .88, .84, .58, .54, & ! larch
       &1.0, .98, .97, .85, .80, .52, .44, & ! DF
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! LP
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! PP
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! LP (for WB)
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! LP (for LM)
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_IE]))

  real, parameter :: MISINT_AHGP_IE(MAXSP_IE,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_IE]))

  real, parameter :: MISINT_APMC_IE(MAXSP_IE,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, &
       &0.01319, -0.01627, 0.00822, & ! DF (for WL)
       &0.01319, -0.01627, 0.00822, & ! DF
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, & ! LP
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00681, -0.00580, 0.00935, & ! PP
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, & ! LP (for WB)
       &0.00112, 0.02170, -0.00171, & ! LP (for LM)
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_IE]))
  character(len=*), parameter :: MISINT_FORMAT_IE = "(' Begin/end MISINTIE: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! KT: formerly MISINT_KT (mistoe/misint_kt_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Kootenai (new N. Idaho) version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !  07-OCT-2005 Lance R. David (FHTET)
  !    Corrected specie codes to match specie codes in FVS.
  !  21-APR-2009 Lance R. David (FMSC)
  !    Change species code L, C, and S to WL, RC, and ES
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_KT(MAXSP_KT) = [character(len=2) :: &
       &'WP', &
       &'WL', &
       &'DF', &
       &'GF', &
       &'WH', &
       &'RC', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'OT']

  integer, parameter :: MISINT_AFIT_KT(MAXSP_KT) = [integer :: &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0]

  real, parameter :: MISINT_ADGP_KT(MAXSP_KT,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, .94, .92, .88, .84, .58, .54, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_KT]))

  real, parameter :: MISINT_AHGP_KT(MAXSP_KT,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_KT]))

  real, parameter :: MISINT_APMC_KT(MAXSP_KT,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, &
       &0.01319, -0.01627, 0.00822, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0], [3,MAXSP_KT]))
  character(len=*), parameter :: MISINT_FORMAT_KT = "(' Begin/end MISINTKT: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! NC: formerly MISINT_NC (mistoe/misint_nc_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Klamath Mountains (Northern
  !  California) version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revisions:
  !  21-APR-2009 Lance R. David (FMSC)
  !    Change speceis codes OC to OS, M to MA.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_NC(MAXSP_NC) = [character(len=2) :: &
       &'OS', &
       &'SP', &
       &'DF', &
       &'WF', &
       &'MA', &
       &'IC', &
       &'BO', &
       &'TO', &
       &'RF', &
       &'PP', &
       &'OH', &
       &'RW']

  integer, parameter :: MISINT_AFIT_NC(MAXSP_NC) = [integer :: &
       &0, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_NC(MAXSP_NC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_NC]))

  real, parameter :: MISINT_AHGP_NC(MAXSP_NC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_NC]))

  real, parameter :: MISINT_APMC_NC(MAXSP_NC,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_NC]))
  character(len=*), parameter :: MISINT_FORMAT_NC = "(' Begin/end MISINTNC: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! PN: formerly MISINT_PN (mistoe/misint_pn_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Pacific Northwest Coast version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     19-OCT-2005 Lance R. David (FHTET)
  !       Corrected specie codes to match specie codes in FVS.
  !  21-APR-2009 Lance R David (FMSC)
  !    Changed species codes CO to CW (Black Cottonwood),
  !    J to WJ (Western Juniper), BC to CH (Bitter Cherry).
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_PN(MAXSP_PN) = [character(len=2) :: &
       &'SF', &
       &'WF', &
       &'GF', &
       &'AF', &
       &'RF', &
       &'SS', &
       &'NF', &
       &'YC', &
       &'IC', &
       &'ES', &
       &'LP', &
       &'JP', &
       &'SP', &
       &'WP', &
       &'PP', &
       &'DF', &
       &'RW', &
       &'RC', &
       &'WH', &
       &'MH', &
       &'BM', &
       &'RA', &
       &'WA', &
       &'PB', &
       &'GC', &
       &'AS', &
       &'CW', &
       &'WO', &
       &'WJ', &
       &'LL', &
       &'WB', &
       &'KP', &
       &'PY', &
       &'DG', &
       &'HT', &
       &'CH', &
       &'WI', &
       &'**', &
       &'OT']

  integer, parameter :: MISINT_AFIT_PN(MAXSP_PN) = [integer :: &
       &0, &
       &0, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_PN(MAXSP_PN,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .82, .82, .82, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_PN]))

  real, parameter :: MISINT_AHGP_PN(MAXSP_PN,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_PN]))

  real, parameter :: MISINT_APMC_PN(MAXSP_PN,3) = transpose(reshape([real :: &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00681, -0.00580, 0.00935, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_PN]))
  character(len=*), parameter :: MISINT_FORMAT_PN = "(' Begin/end MISINTWC: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! SO: formerly MISINT_SO (mistoe/misint_so_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the SORNEC version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !  09/24/04 - Lance R. David (FHTET)
  !    This routine was created from existing diameter growth rates
  !    and mortality coefficients from the original SO variant and
  !    from the CA, EC, WC, TT and UT variants for new SO species.
  !  04-APR-2009 Lance R. David (FMSC)
  !    Changed species code JU to WJ (Western Juniper)
  !  08-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_SO(MAXSP_SO) = [character(len=2) :: &
       &'WP', &
       &'SP', &
       &'DF', &
       &'WF', &
       &'MH', &
       &'IC', &
       &'LP', &
       &'ES', &
       &'SH', &
       &'PP', &
       &'WJ', &
       &'GF', &
       &'AF', &
       &'SF', &
       &'NF', &
       &'WB', &
       &'WL', &
       &'RC', &
       &'WH', &
       &'PY', &
       &'WA', &
       &'RA', &
       &'BM', &
       &'AS', &
       &'CW', &
       &'CH', &
       &'WO', &
       &'WI', &
       &'GC', &
       &'MC', &
       &'MB', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_SO(MAXSP_SO) = [integer :: &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &0, &
       &1, &
       &1, &
       &0, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_SO(MAXSP_SO,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! WP 1
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! SP 2
       &1.0, .98, .97, .85, .80, .52, .44, & ! DF 3
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! WF 4
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! MH 5
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! IC 6
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! LP 7
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! ES 8
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! SH 9
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! PP 10
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WJ 11
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! GF 12
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! AF 13
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! SF 14
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! NF 15
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! WB 16
       &1.0, .94, .92, .88, .84, .58, .54, & ! WL 17
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! RC 18
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! WH 19
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! PY 20
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WA 21
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! RA 22
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! BM 23
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! AS 24
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! CW 25
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! CH 26
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WO 27
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WI 28
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! GC 29
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! MC 30
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! MB 31
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! OS 32
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_SO])) ! OH 33

  real, parameter :: MISINT_AHGP_SO(MAXSP_SO,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WP 1
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! SP 2
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! DF 3
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WF 4
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! MH 5
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! IC 6
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! LP 7
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! ES 8
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! SH 9
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! PP 10
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WJ 11
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! GF 12
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! AF 13
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! SF 14
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! NF 15
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WB 16
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WL 17
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! RC 18
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WH 19
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! PY 20
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WA 21
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! RA 22
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! BM 23
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! AS 24
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! CW 25
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! CH 26
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WO 27
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! WI 28
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! GC 29
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! MC 30
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! MB 31
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! OS 32
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_SO])) ! OH 33

  real, parameter :: MISINT_APMC_SO(MAXSP_SO,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, & ! WP 1
       &0.00112, 0.02170, -0.00171, & ! SP 2
       &0.01319, -0.01627, 0.00822, & ! DF 3
       &0.0, 0.00159, 0.00508, & ! WF 4
       &0.00681, -0.00580, 0.00935, & ! MH 5
       &0.0, 0.0, 0.0, & ! IC 6
       &0.00112, 0.02170, -0.00171, & ! LP 7
       &0.0, 0.0, 0.0, & ! ES 8
       &0.0, 0.00159, 0.00508, & ! SH 9
       &0.00681, -0.00580, 0.00935, & ! PP 10
       &0.0, 0.0, 0.0, & ! JU 11
       &0.0, 0.00159, 0.00508, & ! GF 12
       &0.0, 0.00159, 0.00508, & ! AF 13
       &0.0, 0.00159, 0.00508, & ! SF 14
       &0.0, 0.00159, 0.00508, & ! NF 15
       &0.00112, 0.02170, -0.00171, & ! WB 16
       &0.01319, -0.01627, 0.00822, & ! WL 17
       &0.0, 0.0, 0.0, & ! RC 18
       &0.00681, -0.00580, 0.00935, & ! WH 19
       &0.0, 0.0, 0.0, & ! PY 20
       &0.0, 0.0, 0.0, & ! WA 21
       &0.0, 0.0, 0.0, & ! RA 22
       &0.0, 0.0, 0.0, & ! BM 23
       &0.0, 0.0, 0.0, & ! AS 24
       &0.0, 0.0, 0.0, & ! CW 25
       &0.0, 0.0, 0.0, & ! CH 26
       &0.0, 0.0, 0.0, & ! WO 27
       &0.0, 0.0, 0.0, & ! WI 28
       &0.0, 0.0, 0.0, & ! GC 29
       &0.0, 0.0, 0.0, & ! MC 30
       &0.0, 0.0, 0.0, & ! MB 31
       &0.0, 0.0, 0.0, & ! OS 32
       &0.0, 0.0, 0.0], [3,MAXSP_SO])) ! OH 33
  character(len=*), parameter :: MISINT_FORMAT_SO = "(' Begin/end MISINTSO: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! TT: formerly MISINT_TT (mistoe/misint_tt_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Teton version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     19-OCT-2005 Lance R. David (FHTET)
  !       Corrected specie codes to match specie codes in FVS.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.
  ! SPECIES ORDER FOR TETONS VARIANT:
  !  1=WB,  2=LM,  3=DF,  4=PM,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
  ! 11=UJ, 12=RM, 13=BI, 14=MM, 15=NC, 16=MC, 17=OS, 18=OH
  ! VARIANT EXPANSION:
  ! BS USES ES EQUATIONS FROM TT
  ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
  ! PP USES PP EQUATIONS FROM CI
  ! UJ AND RM USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
  ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
  ! MM USES MM EQUATIONS FROM IE
  ! NC AND OH USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
  ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
  ! OS USES OT (OTHER SP.) EQUATIONS FROM TT

  character(len=2), parameter :: MISINT_ACSP_TT(MAXSP_TT) = [character(len=2) :: &
       &'WB', &
       &'LM', &
       &'DF', &
       &'PM', &
       &'BS', &
       &'AS', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'UJ', &
       &'RM', &
       &'BI', &
       &'MM', &
       &'NC', &
       &'MC', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_TT(MAXSP_TT) = [integer :: &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_TT(MAXSP_TT,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_TT]))

  real, parameter :: MISINT_AHGP_TT(MAXSP_TT,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_TT]))

  real, parameter :: MISINT_APMC_TT(MAXSP_TT,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.01319, -0.01627, 0.00822, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_TT]))
  character(len=*), parameter :: MISINT_FORMAT_TT = "(' Begin/end MISINTTT: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! UT: formerly MISINT_UT (mistoe/misint_ut_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Utah 24 species version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History:
  !  19-JUN-00 Lance David (FHTET)
  !    Five additional species were added to the FVS Utah variant
  !    Two of these are DM hosts BS (index 5, uses PP coefficients
  !    and PI (index 11, uses LP coefficients). The other three new
  !    codes are JU, OA and OT and are not DM hosts. Species ES has
  !    has always been in the UT variant, but NOT a DM host is now
  !    a host and uses the DF coefficients. Gary Dixon (FMSC)
  !    actually did the work, I just looked it over and added this
  !    comment. Thank You, Gary!
  !  21-APR-2009 Lance R. David (FMSC)
  !    Changed species code JU to WJ (Western Juniper)
  !  01-SEP-2009 Lance R. David (FMSC)
  !    Expanded for Utah 24 species variant.
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.
  !     SPECIES LIST FOR UTAH VARIANT. ***** 24 species *****
  !    SPECIES LIST FOR UT VARIANT.
  !    ------FVS UT VARIANT-------
  !     # CD COMMON NAME            SCIENTIFIC NAME
  !     1 WB WHITEBARK PINE         PINUS ALBICAULIS
  !     2 LM LIMBER PINE            PINUS FLEXILIS
  !     3 DF DOUGLAS-FIR            PSEUDOTSUGA MENZIESII
  !     4 WF WHITE FIR              ABIES CONCOLOR
  !     5 BS BLUE SPRUCE            PICEA PUNGENS
  !     6 AS QUAKING ASPEN          POPULUS TREMULOIDES
  !     7 LP LODGEPOLE PINE         PINUS CONTORTA
  !     8 ES ENGLEMANN SPRUCE       PICEA ENGELMANNII
  !     9 AF SUBALPINE FIR          ABIES LASIOCARPA
  !    10 PP PONDEROSA PINE         PINUS PONDEROSA
  !    11 PI COMMON PINYON          PINUS EDULIS
  !    12 WJ WESTERN JUNIPER        JUNIPERUS OCCIDENTALIS
  !    13 GO GAMBEL OAK             QUERCUS GAMBELII
  !    14 PM SINGLELEAF PINYON      PINUS MONOPHYLLA
  !    15 RM ROCKY MOUNTAIN JUNIPER JUNIPERUS SCOPULORUM
  !    16 UJ UTAH JUNIPER           JUNIPERUS OSTEOSPERMA
  !    17 GB BRISTLECONE PINE       PINUS LONGAEVA
  !          (Great Basin)
  !    18 NC NARROWLEAF COTTONWOOD  POPULUS ANGUSTIFOLIA
  !    19 FC FREMONT COTTONWOOD     POPULUS FREMONTII
  !    20 MC CURLLEAF MOUNTAIN-     CERCOCARPUS LEDIFOLIUS
  !          MAHOGANY
  !    21 BI BIGTOOTH MAPLE         ACER GRANDIDENTATUM
  !    22 BE BOX ELDER              ACER NEGUNDO
  !    23 OS OTHER SOFTWOODS
  !    24 OH OTHER HARDWOODS

  character(len=2), parameter :: MISINT_ACSP_UT(MAXSP_UT) = [character(len=2) :: &
       &'WB', &
       &'LM', &
       &'DF', &
       &'WF', &
       &'BS', &
       &'AS', &
       &'LP', &
       &'ES', &
       &'AF', &
       &'PP', &
       &'PI', &
       &'WJ', &
       &'GO', &
       &'PM', &
       &'RM', &
       &'UJ', &
       &'GB', &
       &'NC', &
       &'FC', &
       &'MC', &
       &'BI', &
       &'BE', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_UT(MAXSP_UT) = [integer :: &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_UT(MAXSP_UT,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! 1 WB (    LP  )
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! 2 LM (    LP  )
       &1.0, .98, .97, .85, .80, .52, .44, & ! 3 DF (  DF    )
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! 4 WF (GF      )
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! 5 BS (      PP)
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 6 AS
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! 7 LP (    LP  )
       &1.0, .98, .97, .85, .80, .52, .44, & ! 8 ES (  DF    )
       &1.0, 1.0, 1.0, .98, .95, .70, .50, & ! 9 AF (GF      )
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! 10 PP (      PP)
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! 11 PI (    LP  )
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 12 WJ
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 13 GO
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, & ! 14 PM (    LP  )
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 15 RM
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 16 UJ
       &1.0, 1.0, 1.0, .98, .86, .73, .50, & ! 17 GB (      PP)
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 18 NC
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 19 FC
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 20 MC
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 21 BI
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 22 BE
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, & ! 23 OS
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_UT])) ! 24 OH

  real, parameter :: MISINT_AHGP_UT(MAXSP_UT,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_UT]))

  real, parameter :: MISINT_APMC_UT(MAXSP_UT,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, & ! 1 WB (    LP  )
       &0.00112, 0.02170, -0.00171, & ! 2 LM (    LP  )
       &0.01319, -0.01627, 0.00822, & ! 3 DF (  DF    )
       &0.0, 0.00159, 0.00508, & ! 4 WF (GF      )
       &0.00681, -0.00580, 0.00935, & ! 5 BS (      PP)
       &0.0, 0.0, 0.0, & ! 6 AS
       &0.00112, 0.02170, -0.00171, & ! 7 LP (    LP  )
       &0.01319, -0.01627, 0.00822, & ! 8 ES (  DF    )
       &0.0, 0.00159, 0.00508, & ! 9 AF (GF      )
       &0.00681, -0.00580, 0.00935, & ! 10 PP (      PP)
       &0.00112, 0.02170, -0.00171, & ! 11 PI (    LP  )
       &0.0, 0.0, 0.0, & ! 12 WJ
       &0.0, 0.0, 0.0, & ! 13 GO
       &0.00112, 0.02170, -0.00171, & ! 14 PM (    LP  )
       &0.0, 0.0, 0.0, & ! 15 RM
       &0.0, 0.0, 0.0, & ! 16 UJ
       &0.00681, -0.00580, 0.00935, & ! 17 GB (      PP)
       &0.0, 0.0, 0.0, & ! 18 NC
       &0.0, 0.0, 0.0, & ! 19 FC
       &0.0, 0.0, 0.0, & ! 20 MC
       &0.0, 0.0, 0.0, & ! 21 BI
       &0.0, 0.0, 0.0, & ! 22 BE
       &0.0, 0.0, 0.0, & ! 23 OS
       &0.0, 0.0, 0.0], [3,MAXSP_UT])) ! 24 OH
  character(len=*), parameter :: MISINT_FORMAT_UT = "(' Begin/end MISINTUT: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! WC: formerly MISINT_WC (mistoe/misint_wc_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the Western Cascades version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revision History :
  !     03/01/95 - Lance R. David (MAG)
  !       Exception values for growth modification replaced by
  !       values described in the Interim Dwarf Mistletoe Impact
  !       Modeling System Users Guide and Reference Manual.
  !     06/25/96 - Julie C. Williams-Cipriani (FHTET-FC)
  !       Added SF, WF, GF, NF, WP, PP, and KP to the list of
  !       species affected my mistletoe in the WC variant; using
  !       default mortality & diameter growth values from the UG.
  !     19-OCT-2005 Lance R. David (FHTET)
  !       Corrected specie codes to match specie codes in FVS.
  !     21-APR-2009 Lance R. David (FMSC)
  !       Change species code CO to CW (Black Cottonwood),
  !       J to WJ (Western Juniper), BC to CH (Bitter Cherry).
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.

  character(len=2), parameter :: MISINT_ACSP_WC(MAXSP_WC) = [character(len=2) :: &
       &'SF', &
       &'WF', &
       &'GF', &
       &'AF', &
       &'RF', &
       &'**', &
       &'NF', &
       &'YC', &
       &'IC', &
       &'ES', &
       &'LP', &
       &'JP', &
       &'SP', &
       &'WP', &
       &'PP', &
       &'DF', &
       &'RW', &
       &'RC', &
       &'WH', &
       &'MH', &
       &'BM', &
       &'RA', &
       &'WA', &
       &'PB', &
       &'GC', &
       &'AS', &
       &'CW', &
       &'WO', &
       &'WJ', &
       &'LL', &
       &'WB', &
       &'KP', &
       &'PY', &
       &'DG', &
       &'HT', &
       &'CH', &
       &'WI', &
       &'**', &
       &'OT']

  integer, parameter :: MISINT_AFIT_WC(MAXSP_WC) = [integer :: &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &1, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_WC(MAXSP_WC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_WC]))

  real, parameter :: MISINT_AHGP_WC(MAXSP_WC,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_WC]))

  real, parameter :: MISINT_APMC_WC(MAXSP_WC,3) = transpose(reshape([real :: &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00681, -0.00580, 0.00935, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_WC]))
  character(len=*), parameter :: MISINT_FORMAT_WC = "(' Begin/end MISINTWC: Cycle = ',I5)"

  !-----------------------------------------------------------------------
  ! WS: formerly MISINT_WS (mistoe/misint_ws_mod.f90)
  !-----------------------------------------------------------------------
  !  Purpose:
  !     Mistletoe parameter initialization routine. This routine is
  !  variant dependent and sets the variant dependent variables for other
  !  mistletoe routines. This is the WESSIN version.
  !     DEBUG:  Logical flag to turn debug on and off.
  !     AFIT:   Array of MISFIT data.
  !     ACSP:   Array of CSPARR data.
  !     ADGP:   Array of DGPMDR data.
  !     APMC:   Array of PMCSP data.
  !  Common block variables and parameters:
  !     CSPARR: From MISCOM; 2-char. representations of all species.
  !     DGPDMR: From MISCOM; diameter growth potentials based on species
  !                and DMR (0-6).
  !     ICYC:   From CONTRL; cycle index number.
  !     JOSTND: From CONTRL; logical unit number for stand output.
  !     MISFIT: From MISCOM; tells which species are affected by DM.
  !     PMCSP:  From MISCOM; percent mortality coefficients by species.
  !  Revisions:
  !  01-MAR-2011 Lance R. David (FMSC)
  !    Expanded in conjunction with the FVS WS variant 43 species update.
  !    (Actually created by Gary Dixon. Lance set junipers to non-host.)
  !  12-JUL-2011 Lance R. David (FMSC)
  !    Added arrays for height growth impacts.
  !    Impact values must be supplied by MistHMod keyword.
  !  DIMENSIONS FOR INTERNAL VARIABLES.
  !     SPECIES LIST FOR WESTERN SIERRAS VARIANT.
  !     1 = SUGAR PINE (SP)                   PINUS LAMBERTIANA
  !     2 = DOUGLAS-FIR (DF)                  PSEUDOTSUGA MENZIESII
  !     3 = WHITE FIR (WF)                    ABIES CONCOLOR
  !     4 = GIANT SEQUOIA (GS)                SEQUOIA GIGANTEA
  !     5 = INCENSE CEDAR (IC)                LIBOCEDRUS DECURRENS
  !     6 = JEFFREY PINE (JP)                 PINUS JEFFREYI
  !     7 = CALIFORNIA RED FIR (RF)           ABIES MAGNIFICA
  !     8 = PONDEROSA PINE (PP)               PINUS PONDEROSA
  !     9 = LODGEPOLE PINE (LP)               PINUS CONTORTA
  !    10 = WHITEBARK PINE (WB)               PINUS ALBICAULIS
  !    11 = WESTERN WHITE PINE (WP)           PINUS MONTICOLA
  !    12 = SINGLELEAF PINYON (PM)            PINUS MONOPHYLLA
  !    13 = PACIFIC SILVER FIR (SF)           ABIES AMABILIS
  !    14 = KNOBCONE PINE (KP)                PINUS ATTENUATA
  !    15 = FOXTAIL PINE (FP)                 PINUS BALFOURIANA
  !    16 = COULTER PINE (CP)                 PINUS COULTERI
  !    17 = LIMBER PINE (LM)                  PINUS FLEXILIS
  !    18 = MONTEREY PINE (MP)                PINUS RADIATA
  !    19 = GRAY PINE (GP)                    PINUS SABINIANA
  !         (OR CALIFORNIA FOOTHILL PINE)
  !    20 = WASHOE PINE (WE)                  PINUS WASHOENSIS
  !    21 = GREAT BASIN BRISTLECONE PINE (GB) PINUS LONGAEVA
  !    22 = BIGCONE DOUGLAS-FIR (BD)          PSEUDOTSUGA MACROCARPA
  !    23 = REDWOOD (RW)                      SEQUOIA SEMPERVIRENS
  !    24 = MOUNTAIN HEMLOCK (MH)             TSUGA MERTENSIANA
  !    25 = WESTERN JUNIPER (WJ)              JUNIPERUS OCIDENTALIS
  !    26 = UTAH JUNIPER (UJ)                 JUNIPERUS OSTEOSPERMA
  !    27 = CALIFORNIA JUNIPER (CJ)           JUNIPERUS CALIFORNICA
  !    28 = CALIFORNIA LIVE OAK (LO)          QUERCUS AGRIFOLIA
  !    29 = CANYON LIVE OAK (CY)              QUERCUS CHRYSOLEPSIS
  !    30 = BLUE OAK (BL)                     QUERCUS DOUGLASII
  !    31 = CALIFORNIA BLACK OAK (BO)         QUERQUS KELLOGGII
  !    32 = VALLEY OAK (VO)                   QUERCUS LOBATA
  !         (OR CALIFORNIA WHITE OAK)
  !    33 = INTERIOR LIVE OAK (IO)            QUERCUS WISLIZENI
  !    34 = TANOAK (TO)                       LITHOCARPUS DENSIFLORUS
  !    35 = GIANT CHINKAPIN (GC)              CASTANOPSIS CHRYSOPHYLLA
  !    36 = QUAKING ASPEN (AS)                POPULUS TREMULOIDES
  !    37 = CALIFORNIA-LAUREL (CL)            UMBELLULARIA CALIFORNICA
  !    38 = PACIFIC MADRONE (MA)              ARBUTUS MENZIESII
  !    39 = PACIFIC DOGWOOD (DG)              CORNUS NUTTALLII
  !    40 = BIGLEAF MAPLE (BM)                ACER MACROPHYLLUM
  !    41 = CURLLEAF MOUNTAIN-MAHOGANY (MC)   CERCOCARPUS LEDIFOLIUS
  !    42 = OTHER SOFTWOODS (OS)
  !    43 = OTHER HARDWOODS (OH)
  !  BASE FVS SURROGATE EQUATION ASSIGNMENT:
  !    FROM EXISTING WS EQUATIONS --
  !      USE 1(SP) FOR 11(WP) AND 24(MH)
  !      USE 2(DF) FOR 22(BD)
  !      USE 3(WF) FOR 13(SF)
  !      USE 4(GS) FOR 23(RW)
  !      USE 6(JP) FOR 12(PM)
  !      USE 8(PP) FOR 18(MP)
  !      USE 34(TO) FOR 35(GC), 36(AS), 37(CL), 38(MA), AND 39(DG)
  !      USE 31(BO) FOR 28(LO), 29(CY), 30(BL), 32(VO), 33(IO), 40(BM), AND
  !                     43(OH)
  !    FROM CA VARIANT --
  !      USE CA11(KP) FOR 14(KP), 15(FP), 16(CP), 17(LM), 19(GP), 20(WE), 25(WJ),
  !                     26(WJ), AND 27(CJ)
  !      USE CA12(LP) FOR 9(LP) AND 10(WB)
  !    FROM SO VARIANT --
  !      USE SO30(MC) FOR 41(MC)
  !    FROM UT VARIANT --
  !      USE UT17(GB) FOR 21(GB)
  !  DATA STATEMENTS
  !  Species character representations

  character(len=2), parameter :: MISINT_ACSP_WS(MAXSP_WS) = [character(len=2) :: &
       &'SP', &
       &'DF', &
       &'WF', &
       &'GS', &
       &'IC', &
       &'JP', &
       &'RF', &
       &'PP', &
       &'LP', &
       &'WB', &
       &'WP', &
       &'PM', &
       &'SF', &
       &'KP', &
       &'FP', &
       &'CP', &
       &'LM', &
       &'MP', &
       &'GP', &
       &'WE', &
       &'GB', &
       &'BD', &
       &'RW', &
       &'MH', &
       &'WJ', &
       &'UJ', &
       &'CJ', &
       &'LO', &
       &'CY', &
       &'BL', &
       &'BO', &
       &'VO', &
       &'IO', &
       &'TO', &
       &'GC', &
       &'AS', &
       &'CL', &
       &'MA', &
       &'DG', &
       &'BM', &
       &'MC', &
       &'OS', &
       &'OH']

  integer, parameter :: MISINT_AFIT_WS(MAXSP_WS) = [integer :: &
       &1, &
       &1, &
       &1, &
       &0, &
       &0, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &1, &
       &0, &
       &1, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0, &
       &0]

  real, parameter :: MISINT_ADGP_WS(MAXSP_WS,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, .98, .95, .70, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, .98, .86, .73, .50, &
       &1.0, .98, .97, .85, .80, .52, .44, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, .94, .80, .59, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [7,MAXSP_WS]))

  real, parameter :: MISINT_AHGP_WS(MAXSP_WS,7) = transpose(reshape([real :: &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, &
       ! Bug 4: no original AHGP initialization from this row onward.
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0], [7,MAXSP_WS]))

  real, parameter :: MISINT_APMC_WS(MAXSP_WS,3) = transpose(reshape([real :: &
       &0.00112, 0.02170, -0.00171, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.00159, 0.00508, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.00159, 0.00508, &
       &0.00681, -0.00580, 0.00935, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.0, 0.00159, 0.00508, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.00112, 0.02170, -0.00171, &
       &0.00112, 0.02170, -0.00171, &
       &0.00681, -0.00580, 0.00935, &
       &0.01319, -0.01627, 0.00822, &
       &0.0, 0.0, 0.0, &
       &0.00112, 0.02170, -0.00171, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0, &
       &0.0, 0.0, 0.0], [3,MAXSP_WS]))

  ! Bug 4: these repeated ADGP statements were ignored by the original
  ! gfortran build. Their literals are retained here for upstream review.
  ! data ((ADGP(I,J),J = 1,7),I = 11,20)/&
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 11 (WP) (    LP  )
  ! &1.0, 1.0, 1.0, .98, .86, .73, .50,& ! 12 (PM) (      PP)
  ! &1.0, 1.0, 1.0, .98, .95, .70, .50,& ! 13 (SF) (GF      )
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 14 (KP) (    LP  )
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 15 (FP) (    LP  )
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 16 (CP) (    LP  )
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 17 (LM) (    LP  )
  ! &1.0, 1.0, 1.0, .98, .86, .73, .50,& ! 18 (MP) (      PP)
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 19 (GP) (    LP  )
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59/ ! 20 (WE) (    LP  )
  ! data ((ADGP(I,J),J = 1,7),I = 21,30)/&
  ! &1.0, 1.0, 1.0, .98, .86, .73, .50,& ! 21 (GB  (      PP)
  ! &1.0, .98, .97, .85, .80, .52, .44,& ! 22 (BD) (  DF    )
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 23 (RW)
  ! &1.0, 1.0, 1.0, 1.0, .94, .80, .59,& ! 24 (MH) (    LP  )
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 25 (WJ)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 26 (UJ)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 27 (CJ)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 28 (LO)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 29 (CY)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/ ! 30 (BL)
  ! data ((ADGP(I,J),J = 1,7),I = 31,40)/&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 31 (BO)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 32 (VO)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 33 (IO)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 34 (TO)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 35 (GC)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 36 (AS)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 37 (CL)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 38 (MA)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 39 (DG)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/ ! 40 (BM)
  ! data ((ADGP(I,J),J = 1,7),I = 41,MAXSP_TABLE)/&
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 41 (MC)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0,& ! 42 (OS)
  ! &1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0/ ! 43 (OH)
  ! !  Height growth potential rates
  ! !....
  ! !.... Using Douglas-fir height growth impact values described in:
  ! !....
  ! !.... Marshall, Katy 2007. Permanent plots for measuring spread and
  ! !.... impact of Douglas-fir dwarf mistletoe in the Southern Oregon
  ! !.... Cascades, Pacific Northwest Region: Results of the ten year
  ! !.... remeasurement. USDA Forest Service, Pacific Northwest Region,
  ! !.... Southwest Oregon Forest Insect and Disease Service Center,
  ! !.... Central Point, Oregon. SWOFIDSC-07-04. 34 pp.
  ! !....
  ! !.... Default values for DF in this table would be:
  ! !.... &   1.0,1.0,1.0,.95,.65,.50,.10,
  ! !.... So that impacts are not unknowingly applied to projections,
  ! !.... the values must be supplied with the MistHMod keyword.
  ! !.... when appropriat default values are developed, they will be
  ! !.... set here.
  ! data ((ADGP(I,J),J = 1,7),I = 11,20)/&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 11 (WP)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 12 (PM)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 13 (SF)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 14 (KP)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 15 (FP)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 16 (CP)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 17 (LM)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 18 (MP)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 19 (GP)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/ ! 20 (WE)
  ! data ((ADGP(I,J),J = 1,7),I = 21,30)/&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 21 (GB
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 22 (BD)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 23 (RW)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 24 (MH)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 25 (WJ)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 26 (UJ)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 27 (CJ)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 28 (LO)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 29 (CY)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/ ! 30 (BL)
  ! data ((ADGP(I,J),J = 1,7),I = 31,40)/&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 31 (BO)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 32 (VO)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 33 (IO)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 34 (TO)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 35 (GC)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 36 (AS)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 37 (CL)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 38 (MA)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 39 (DG)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/ ! 40 (BM)
  ! data ((ADGP(I,J),J = 1,7),I = 41,MAXSP_TABLE)/&
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 41 (MC)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0,& ! 42 (OS)
  ! &1.0,1.0,1.0,1.0,1.0,1.0,1.0/ ! 43 (OH)
  ! !  Mortality coefficients                         DM Model specie
  ! !----------                                       coeffs assigned
  character(len=*), parameter :: MISINT_FORMAT_WS = "(' Begin/end MISINTWS: Cycle = ',I5)"

contains

  subroutine MISINT_FAMILY
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    use MISCOM_MOD, only: CSPARR
    use CONTRL_MOD, only: VARACD
    implicit none

    select case (CFG_VARIANTCD)
    case ('AK')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_AK, &
           &MISINT_ACSP_AK, &
           &MISINT_AFIT_AK, &
           &MISINT_ADGP_AK, &
           &MISINT_APMC_AK, &
           &MISINT_AHGP_AK)
    case ('BC')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_BC, &
           &MISINT_ACSP_BC, &
           &MISINT_AFIT_BC, &
           &MISINT_ADGP_BC, &
           &MISINT_APMC_BC)
    case ('BM')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_BM, &
           &MISINT_ACSP_BM, &
           &MISINT_AFIT_BM, &
           &MISINT_ADGP_BM, &
           &MISINT_APMC_BM, &
           &MISINT_AHGP_BM)
    case ('CA','OC')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_CA, &
           &MISINT_ACSP_CA, &
           &MISINT_AFIT_CA, &
           &MISINT_ADGP_CA, &
           &MISINT_APMC_CA, &
           &MISINT_AHGP_CA)
      ! OC shares CA tables with this one species code override.
      if (VARACD.eq.'OC') CSPARR(4) = 'GF'
    case ('CI')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_CI, &
           &MISINT_ACSP_CI, &
           &MISINT_AFIT_CI, &
           &MISINT_ADGP_CI, &
           &MISINT_APMC_CI, &
           &MISINT_AHGP_CI)
    case ('EC')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_EC, &
           &MISINT_ACSP_EC, &
           &MISINT_AFIT_EC, &
           &MISINT_ADGP_EC, &
           &MISINT_APMC_EC, &
           &MISINT_AHGP_EC)
    case ('EM')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_EM, &
           &MISINT_ACSP_EM, &
           &MISINT_AFIT_EM, &
           &MISINT_ADGP_EM, &
           &MISINT_APMC_EM, &
           &MISINT_AHGP_EM)
    case ('IE')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_IE, &
           &MISINT_ACSP_IE, &
           &MISINT_AFIT_IE, &
           &MISINT_ADGP_IE, &
           &MISINT_APMC_IE, &
           &MISINT_AHGP_IE)
    case ('KT')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_KT, &
           &MISINT_ACSP_KT, &
           &MISINT_AFIT_KT, &
           &MISINT_ADGP_KT, &
           &MISINT_APMC_KT, &
           &MISINT_AHGP_KT)
    case ('NC')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_NC, &
           &MISINT_ACSP_NC, &
           &MISINT_AFIT_NC, &
           &MISINT_ADGP_NC, &
           &MISINT_APMC_NC, &
           &MISINT_AHGP_NC)
    case ('OP','PN')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_PN, &
           &MISINT_ACSP_PN, &
           &MISINT_AFIT_PN, &
           &MISINT_ADGP_PN, &
           &MISINT_APMC_PN, &
           &MISINT_AHGP_PN)
      ! OP uses Pacific madrone and tanoak in these PN table slots.
      if (VARACD.eq.'OP') then
        CSPARR(23) = 'MA'
        CSPARR(24) = 'TO'
      end if
    case ('SO')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_SO, &
           &MISINT_ACSP_SO, &
           &MISINT_AFIT_SO, &
           &MISINT_ADGP_SO, &
           &MISINT_APMC_SO, &
           &MISINT_AHGP_SO)
    case ('TT')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_TT, &
           &MISINT_ACSP_TT, &
           &MISINT_AFIT_TT, &
           &MISINT_ADGP_TT, &
           &MISINT_APMC_TT, &
           &MISINT_AHGP_TT)
    case ('UT')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_UT, &
           &MISINT_ACSP_UT, &
           &MISINT_AFIT_UT, &
           &MISINT_ADGP_UT, &
           &MISINT_APMC_UT, &
           &MISINT_AHGP_UT)
    case ('WC')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_WC, &
           &MISINT_ACSP_WC, &
           &MISINT_AFIT_WC, &
           &MISINT_ADGP_WC, &
           &MISINT_APMC_WC, &
           &MISINT_AHGP_WC)
    case ('WS')
      call COPY_MISTLETOE_DEFAULTS(MISINT_FORMAT_WS, &
           &MISINT_ACSP_WS, &
           &MISINT_AFIT_WS, &
           &MISINT_ADGP_WS, &
           &MISINT_APMC_WS, &
           &MISINT_AHGP_WS)
    case default
      call DISPATCH_UNBOUND('MISINT_FAMILY')
    end select

  contains

    subroutine COPY_MISTLETOE_DEFAULTS(DEBUG_FORMAT,ACSP,AFIT,ADGP,APMC,AHGP)
      use VARCFG_MOD, only: CFG_MAXSP
      use DBCHK_MOD, only: DBCHK
      use MISCOM_MOD, only: MISFIT, DGPDMR, HGPDMR, PMCSP
      use CONTRL_MOD, only: ICYC, JOSTND
      implicit none

      character(len=*), intent(in) :: DEBUG_FORMAT
      character(len=2), intent(in) :: ACSP(:)
      integer, intent(in) :: AFIT(:)
      real, intent(in) :: ADGP(:,:),APMC(:,:)
      real, optional, intent(in) :: AHGP(:,:)
      logical :: DEBUG
      integer :: I,J

      call DBCHK(DEBUG,'MISINT',6,ICYC)
      if (DEBUG) write(JOSTND,DEBUG_FORMAT)ICYC

      do I = 1,CFG_MAXSP
        MISFIT(I) = AFIT(I)
        CSPARR(I) = ACSP(I)
        do J = 1,7
          DGPDMR(I,J) = ADGP(I,J)
          if (present(AHGP)) HGPDMR(I,J) = AHGP(I,J)
        end do
        do J = 1,3
          PMCSP(I,J) = APMC(I,J)
        end do
      end do
    end subroutine COPY_MISTLETOE_DEFAULTS

  end subroutine MISINT_FAMILY

end module MISINT_FAMILY_MOD
