!==============================!
!   canada/fire/bc : fmvinit   !
!==============================!
! CANADA-FIRE-BC $Id$
! BC implementation of FMVINIT (SP11 + MOD14), renamed FMVINIT_BC. The BC
! BINDIMPL routine binds it to the dispatcher in dispatch/fmvinit_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged except
! that SP23 moved the species loop into FMVINIT_BC_SPECIES.
module FMVINIT_BC_MOD
  implicit none
  private
  public :: FMVINIT_BC, FMVINIT_BC_SPECIES

contains

  subroutine FMVINIT_BC
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW, LOAD_FIRE_SPECIES_ROW, STORE_FIRE_SPECIES_ROW
    use VARCFG_MOD, only: CFG_MAXSP
    use FMCOM_MOD, only: DKR, HTR1, HTR2, HTXSFT, LIMBRK, LVWEST, OLDICT, NZERO, PBSCOR, &
         &PBSOFT, PBSIZE, PBSMAL, PBTIME, PRDUFF, SNPRCL, TODUFF
    use FMFCOM_MOD, only: CANCLS, CORFAC, IDRYB, IDRYE, LOWDBH, POTEMP, PREWND, SLCRIT, &
         &CFIM_ON, CFIM_BD, CFIM_DC, CFIM_INPUT
    implicit none

    !  PURPOSE:
    !  INITIALIZE VARIANT-SPECIFIC VARIABLES FOR THE FIRE MODEL
    !  CALLED FROM: FMINIT

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    ! Variables
    integer :: I,J
    type(FIRE_SPECIES_ROW) :: ROW

    LVWEST = .true. ! WESTERN VARIANT

    CANCLS(1) = 5.0
    CANCLS(2) = 17.5
    CANCLS(3) = 37.5
    CANCLS(4) = 75.0

    CORFAC(1) = 0.5
    CORFAC(2) = 0.3
    CORFAC(3) = 0.2
    CORFAC(4) = 0.1

    SNPRCL(1) = 0
    SNPRCL(2) = 12
    SNPRCL(3) = 18
    SNPRCL(4) = 24
    SNPRCL(5) = 30
    SNPRCL(6) = 36

    LOWDBH(1) = 0.0
    LOWDBH(2) = 5.0
    LOWDBH(3) = 10.0
    LOWDBH(4) = 20.0
    LOWDBH(5) = 30.0
    LOWDBH(6) = 40.0
    LOWDBH(7) = 50.0

    !  SET POTENTIAL FIRE TEMPERATURES AND WINDSPEEDS

    PREWND(1) = 20.
    PREWND(2) = 6.
    POTEMP(1) = 70.
    POTEMP(2) = 70.

    DKR(1,1) = 0.12 ! <0.25"
    DKR(2,1) = 0.12 ! 0.25 - 1"
    DKR(3,1) = 0.09 ! 1 - 3"
    DKR(4,1) = 0.03 ! 3 - 6"
    DKR(5,1) = 0.03 ! 6-12"  Advice of Walt Klenner July 2021: 95% of CWD gone in 100y => 0.025
    DKR(6,1) = 0.03 ! 12-20"ma
    DKR(7,1) = 0.03 ! 20-35"
    DKR(8,1) = 0.03 ! 35-50"
    DKR(9,1) = 0.03 ! >50"

    do I = 1,9
       do J = 2,4
          DKR(I,J) = DKR(I,1)
       end do
    end do

    !     LITTER LOSS/YR (10) AND DUFF LOSS/YR (11)
    !     Annual decay rates (proportion lost/yr) are taken from Kurz et al. 2009
    !     Ecological Modelling 220: 480-504, Table 4
    !     LITTER ... AG very fast
    !     DUFF ... BG slow

    do J = 1,4
       DKR(10,J) = 0.355
       DKR(11,J) = 0.0033
    end do

    !     DUFF PRODUCTION RATES 'PRDUFF' ARE A PROPORTION OF THE OVERALL
    !     DECAY RATE: 'DKR'.

    do I = 1,MXFLCL
       do J = 1,4
          PRDUFF(I,J) = 0.02
          TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
       end do
    end do

    !     SET ALL THE SNAG PARAMETERS HERE (THOSE WHICH ARE UNDER USER CONTROL).
    !     ALSO SET LIMBRK.  NZERO COULD BE UNDER USER-CONTROL ONE DAY.

    !     VALUE OF HTXSFT BASED ON CONVERTING PL HEIGHT-LOSS RATE TO DF (19.5)
    !     AND PP RATE TO ~DF/SPRUCE (10.2, 2.1); USE 10.0

    NZERO = 0.01
    LIMBRK = 0.01
    HTXSFT = 2.0
    HTR1 = 0.0228
    HTR2 = 0.01
    do I = 1,CFG_MAXSP
       ROW = LOAD_FIRE_SPECIES_ROW(I)
       call FMVINIT_BC_SPECIES(I,ROW)
       call STORE_FIRE_SPECIES_ROW(I,ROW)
    end do

    !     ** SPECIES-LEVEL VARIABLE ASSIGNMENT **

    !  V2T() - UNITS ARE LB/CUFT BY SPECIES FRIN 'WOOD HANDBOOK' USDA
    !  FOREST PRODUCTS AG. HANDBOOK 72.  1974. DENSITY OF PINYON, JUNIPER,
    !  GAMBEL FROM CHOJNACKY 1992.

    !     [TO CONVERT G/CM**3 TO LB/FT**3, MULTIPLY 'X' G/CM**3 * 62.372]

    !     LEAFLF() - LIFETIME (YRS) OF LEAVES/NEEDLES

    !     TFALL() - TIME TO FALL FOR DEAD CROWN COMPONENTS. THIS VARIABLE
    !     IS NOT UNDER USER-CONTROL BUT MIGHT BE SOMEDAY.
    !     TFALL INDEXING USES CROWNW() DIMENSIONS, I.E.

    !     0 :  FOLIAGE
    !     1 : <0.25"
    !     2 :  0.25" -   1"
    !     3 :  1"    -   3"
    !     4 :  3"    -   6"
    !     5 :  6"    -  12"

    !  NOTE: IF ANY TFALL VALUE IS GT 25, YOU SHOULD RE-DIM TFMAX IN FMPARM.

    !     ALLDWN() - YEARS DEAD AT WHICH ALL SNAGS WILL BE FALLEN
    !     DECAYX() - DECAY RATE MULTIPLIER       (PP = 1.0)
    !     FALLX()  - FALL RATE MULTIPLIER        (PP = 1.0)
    !     HTX()    - HEIGHT-LOSS RATE MULTIPLIER (PP = 1.0)

    !     ** NOTE THAT SNAG RATE PARAMETERS ARE ALL RELATIVE TO PP **

    !     DKRCLS() - DECAY RATE CLASS 1 (V.SLOW) TO 4 (FAST). MODEL USERS
    !     CAN USE THE FUELDCAY KEYWORD TO REASSIGN RATES WITHIN THE 4
    !     CLASSES, AND THE FUELPOOL KEYWORD TO REASSIGN CLASS


    !     PARAMETERS FOR POST-BURN SNAG FALL RATES:

    PBSCOR = 0.0
    PBSOFT = 1.0
    PBSMAL = 0.9
    PBSIZE = 12.0
    PBTIME = 7.0

    !     THE LODGEPOLE PINE COVER TYPE METAGROUP **FMCFMD**

    OLDICT = 0

    !     DROUGHT START AND END YEARS

    IDRYB = 0
    IDRYE = 0

    !     CRITICAL % CHANGE REQUIERED TO TRIGGER ACTIVITY FUELS

    SLCRIT = 10.0

    !     CFIM INITIALIZATIONS

    !     SET TO TRUE VIA KEYWORD ONLY
    CFIM_ON = .false.
    !     BULK DENSITY
    CFIM_BD = 80.0
    !     DROUGHT CODE
    CFIM_DC = 300.0
    !     fuel_density(kg/m^3)                rho_surf     398.0
    CFIM_INPUT(17) = 398.0
    !     surface_area_to_volume_ratio(1/m)   sigma_surf   3092.0
    CFIM_INPUT(16) = 3092
    !     surface_area_to_volume_ratio(1/m)   sigma_can    5401.0
    CFIM_INPUT(19) = 5401.0
    !     canopy_fuel_particle_diameter(m)    diameter        0.00074
    CFIM_INPUT(21) = 0.00074
    !     canopy_fuel_particle_length(m)      length          0.10
    CFIM_INPUT(23) = 0.10
    !     time_step(s)                        tstep           1
    CFIM_INPUT(7) = 1.0
    !     iterations                          iters         150
    CFIM_INPUT(8) = 150.0
    !     x_starting_position(m)              xstart          8.0
    CFIM_INPUT(9) = 8.0

    !     END OF CFIM INITIALIZATIONS

    return
  end subroutine FMVINIT_BC

  ! The species rows of FMVINIT_BC, unchanged. FMVINIT_BC stores them
  ! for its own run. SP23 fire and snag donors read them for mapped species.
  subroutine FMVINIT_BC_SPECIES(I,ROW)
    use FMSPECIES_MOD, only: FIRE_SPECIES_ROW
    implicit none
    integer, intent(in) :: I
    type(FIRE_SPECIES_ROW), intent(inout) :: ROW
    integer :: J

    ROW%PSOFT = 0.0

    select case (I)

       !  WESTERN WHITE PINE (USES PP FOR MOST WP ATTRIBUTES)

    case (1)
       ROW%V2T = 22.5
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  WESTERN LARCH (USES SIMILARITY TO PP FOR SOME WL ATTRIBUTES)

    case (2)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  DOUGLAS-FIR

    case (3)
       ROW%V2T = 28.1
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  GRAND FIR

    case (4)
       ROW%V2T = 21.8
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  WESTERN HEMLOCK

    case (5)
       ROW%V2T = 26.2
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  WESTERN REDCEDAR (USES DF FOR SOME RC ATTRIBUTES)

    case (6)
       ROW%V2T = 19.3
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 20.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 2
       ROW%LSW = .true.

       !  LODGEPOLE PINE

    case (7)
       ROW%V2T = 23.7
       ROW%LEAFLF = 3.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  ENGELMANN SPRUCE

    case (8)
       ROW%V2T = 20.6
       ROW%LEAFLF = 6.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  SUBALPINE FIR

    case (9)
       ROW%V2T = 19.3
       ROW%LEAFLF = 7.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 90.0
       ROW%DECAYX = 0.9
       ROW%FALLX = 1.1
       do J = 1,4
          ROW%HTX(J) = 1.1
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  PONDEROSA PINE

    case (10)
       ROW%V2T = 23.7
       ROW%LEAFLF = 4.0
       ROW%TFALL(3) = 10.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .true.

       !  PAPER BIRCH

    case (11)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  QUAKING ASPEN

    case (12)
       ROW%V2T = 21.8
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  COTTONWOOD

    case (13)
       ROW%V2T = 19.3 !black cottonwood
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

       !  OTHER SOFTWOODS (USE DOUGLAS-FIR)

    case (14)
       ROW%V2T = 28.1
       ROW%LEAFLF = 5.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 110.0
       ROW%DECAYX = 1.1
       ROW%FALLX = 0.9
       do J = 1,4
          ROW%HTX(J) = 0.9
       end do
       ROW%DKRCLS = 3
       ROW%LSW = .true.

       !  OTHER HARDWOODS (USE BIRCH)

    case (15)
       ROW%V2T = 29.9
       ROW%LEAFLF = 1.0
       ROW%TFALL(3) = 15.0
       ROW%ALLDWN = 100.0
       ROW%DECAYX = 1.0
       ROW%FALLX = 1.0
       do J = 1,4
          ROW%HTX(J) = 1.0
       end do
       ROW%DKRCLS = 4
       ROW%LSW = .false.

    end select

    ROW%TFALL(1) = 5.0
    ROW%TFALL(2) = ROW%TFALL(1)
    ROW%TFALL(4) = ROW%TFALL(3)
    ROW%TFALL(5) = ROW%TFALL(3)

    !       DEAD LEAF FALL CANNOT BE > LIVE

    ROW%TFALL(0) = MIN(2.0, ROW%LEAFLF)

    !       TFALL(I,3) CANNOT BE < TFALL(I,2)

    if (ROW%TFALL(2) .gt. ROW%TFALL(3)) then
       ROW%TFALL(2) = ROW%TFALL(3)
    end if

    !       CONVERT LB/FT**3 TO TONS/FT**3

    ROW%V2T = ROW%V2T / 2000.0

  end subroutine FMVINIT_BC_SPECIES

end module FMVINIT_BC_MOD
