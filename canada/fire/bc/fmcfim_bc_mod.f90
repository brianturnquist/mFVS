!=============================!
!   canada/fire/bc : fmcfim   !
!=============================!
! CANADA-FIRE-BC $Id$
! BC, ON implementation of FMCFIM (SP08 + MOD14), renamed FMCFIM_BC. Each of
! these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/excfim_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FMCFIM_BC_MOD
  implicit none
  private
  public :: FMCFIM_BC, CFIM_DEBUG_FILE

contains

  subroutine FMCFIM_BC (IYR, FMD, UWIND, IBYRAM, FLAMEHT, CANBURN, ROS)
    use FMGFMV_MOD, only: FMGFMV
    use DBCHK_MOD, only: DBCHK
    use METRIC_MOD, only: MTOFT, FTTOM, MITOKM, FTOC1, FTOC2
    use FMCOM_MOD, only: FOLMC, FMSLOP
    use FMFCOM_MOD, only: ACTCBH, ATEMP, DEPTH, FMOD, FWG, FWT, IFLOGIC, MEXT, MOIS, MPS, ULHV, &
         &CFIM_INPUT
    use PLOT_MOD, only: AVH
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !     CALLED FROM: FMBURN
    !                  FMPOFL
    !     CALLS cfim.cpp

    !  PURPOSE:
    !     THIS SUBROUTINE IS THE INTERFACE BETWEEN FFE AND THE CFIM FIRE
    !     CALCULATIONS

    !  CALL LIST DEFINITIONS:
    !     IYR:  CURRENT YEAR
    !     FMD:  FUEL MODEL THAT IS USED IN THE STATIC CASE

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !DEC$ ATTRIBUTES DLLIMPORT :: CFIM_DRIVER
#if !(_WIN64)
    !DEC$ ATTRIBUTES ALIAS:'_CFIM_DRIVER' :: CFIM_DRIVER
#endif

    ! Variables
    integer :: iyr,RC
    integer :: FMD
    real    :: CFIM_OUTPUT(10)
    real    :: FMINFO(13),LHV
    logical :: debug
    integer :: I,J
    real    :: MWIND,KTEMP,UWIND
    real    :: IBYRAM,FLAMEHT,ROS
    integer :: CANBURN,INB

    integer :: cfim_driver

    !     check for debug

    call dbchk (debug,'FMCFIM',6,icyc)
    if (debug) write(jostnd,7) icyc, iyr
    7 format(' FMCFIM cycle=',i2,' iyr=',i5)

    !     ALL CFIM_INPUT VARIABLES THAT ARE NOT SET HERE
    !     ARE SET BY KEYWORD IN FMIN

    !     CONSTANTS
    !     ignition_temperature(K)---igtemp              600.0
    CFIM_INPUT(6) = 600.0

    !     heat_content(J/kg)---hc                       18600.0
    CFIM_INPUT(18) = 18600.0

    !     DEPENDS ON STAND CONDITION OR USER-DEFINED FIRE VARIABLES
    !     10m_wind(m/s)---10   (test=7)
    MWIND = UWIND * MItoKM * 1000. / (60. * 60.)
    CFIM_INPUT(1) = MWIND

    !     slope - percent (test=0)
    CFIM_INPUT(2) = FMSLOP

    !     ambient_temperature(K)---Ta (test = 300)
    KTEMP = ATEMP*FtoC1+FtoC2 + 273.15
    CFIM_INPUT(3) = KTEMP

    !     stand_height(m)---sh                          13.0
    CFIM_INPUT(4) = AVH * FTtoM

    !     wind_attenuation_coefficient---alpha          1.2
    !     'HOW TO CALCULATE??
    !       CURRENTLY SET TO 1, BECAUSE USING A WIND FACTOR THAT HAS ALREADY BEEN REDUCED
    CFIM_INPUT(5) = 1

    !     SURFACE_INPUTS
    !     fuel_model_number---FuelModelNumber                   2
    CFIM_INPUT(10) = FMD

    !     1_hour_fuel_moisture(fraction)---FuelMoisture[0]          0.05
    !     10_hour_fuel_moisture(fraction)---FuelMoisture[1]         0.06
    !     100_hour_fuel_moisture(fraction)---FuelMoisture[2]        0.07
    !     live_herbaceous(fraction)---FuelMoisture[3]               0.3
    !     live_woody(fraction)---FuelMoisture[4]                    1.0
    I = 10
    do J = 1, 3
       I = I + 1
       CFIM_INPUT(I) = MOIS(1,J)
    end do
    CFIM_INPUT(14) = MOIS(2,1)
    CFIM_INPUT(15) = MOIS(2,2)

    !     canopy_base_height(m)---canbaseht                 5.0
    CFIM_INPUT(20) = ACTCBH * FTtoM

    !     foliar_moisture_content---FMC                     1.0
    !       NOTE THAT FOLMC IS ON SCALE 0-100, AND WE NEED 0-1
    CFIM_INPUT(22) = FOLMC / 100.0

    !     canopy_fuel_density(kg/m^3)---rho_can             398.0
    !     DO NOT USE CROWN BULK DENSITY (already in kg/m3)
    !       CBD IS NOT THE SAME AS CANOPY FUEL DENSITY
    !       FOR NOW, KEEP CANOPY FUEL DENSITY AS A CONSTANT
    CFIM_INPUT(24) = 398.0

    !       PREDICTED CONSUMPTION OF DUFF, LITTER
    !       THIS IS NOW DONE IN FMCONS, INCLUDING LOADING THE CFIM_INPUT ARRAY
    !      CFIM_INPUT(25) = FFC + WFC

    FLAMEHT = 0.0
    IBYRAM = 0.0
    ROS = 0.0

    !     The CFIM model does not have access to FM common blocks.
    !     Therefore, load Fuel model information into an array to pass
    !     to it.
    do INB = 1,MXFMOD
       if (FMOD(INB).eq.0.or. FWT(INB) .le.0.0) goto 800

       !       LOAD UP THE FUEL MODEL VARIABLES
       call FMGFMV(IYR, FMOD(INB))

       !       FUEL LOADING (convert from LB/FT2 to T/A)
       FMINFO(1) = FWG(1,1) * 43560./2000.
       FMINFO(2) = FWG(1,2) * 43560./2000.
       FMINFO(3) = FWG(1,3) * 43560./2000.
       FMINFO(4) = FWG(1,4) * 43560./2000.
       FMINFO(5) = FWG(2,1) * 43560./2000.

       !       SAV RATIO (1/FT)
       FMINFO(6) = MPS(1,1)
       FMINFO(7) = MPS(2,1)
       FMINFO(8) = MPS(2,2)

       !       HEAT CONTENT (LOGIC COPIED FROM FMFINT)
       if (FMD .eq.106) then
          LHV = 9000.0
       else if (IFLOGIC .eq.2) then
          LHV = ULHV
       else
          LHV = 8000.0
       end if
       FMINFO(9) = LHV
       FMINFO(10) = LHV
       FMINFO(11) = LHV

       !       DEPTH AND MOIS OF EXTINCTION
       FMINFO(12) = DEPTH
       FMINFO(13) = MEXT(1)

       call CFIM_DEBUG_FILE
       RC = 0
       RC = cfim_driver(CFIM_INPUT,CFIM_OUTPUT,FMINFO)

       !       CFIM_output[0] = maxparttemp;
       !       CFIM_output[1] = flag;0.

       !       CFIM_output[2] = iByram;
       !       CFIM_output[3] = taur;
       !       CFIM_output[4] = ROS;
       !       CFIM_output[5] = flamedepth;
       !       CFIM_output[6] = flameheight;
       !       CFIM_output[7] = FlameLength;

       !       CHECK UNITS. IS THIS BTU\M\MIN?
       !       FLAG > 0 MEANS THAT THE CANOPY INGITED
       !         DON'T USE WEIGHTING FOR THIS ONE - IF ANY FUEL
       !         MODEL INGITES THE CANOPY, THEN SET THAT.
       if (CANBURN .eq.0) CANBURN = INT(CFIM_OUTPUT(2))

       FLAMEHT = FLAMEHT + CFIM_OUTPUT(7) * FWT(INB)
       IBYRAM = IBYRAM + CFIM_OUTPUT(3) * FWT(INB)
       ROS = ROS + CFIM_OUTPUT(5) * FWT(INB)

       800 continue
    end do
    !       CHECK UNITS. IS THIS BTU\M\MIN?
    IBYRAM = IBYRAM / MtoFT
    FLAMEHT = FLAMEHT * MtoFT
    !       CHECK UNITS. ROS IS IN M/S FROM CFIM. CHANGE TO FT/MIN (MtoFT / (1/60) = .00508)
    ROS = ROS / 0.00508

    return
  end subroutine FMCFIM_BC

  !     CFIM APPENDS TO CFIMdebug.txt. DELETE AN EARLIER RUN'S FILE, BUT KEEP THE
  !     LINES THAT THIS RUN WROTE BEFORE A RESTART. PUTSTD ALSO CALLS THIS, SO THAT A
  !     STAND STOPPED BEFORE ITS FIRST CFIM CALCULATION DOES NOT ADD TO AN OLD FILE.

  subroutine CFIM_DEBUG_FILE
    use GLBLCNTL_MOD, only: ORIGINALRESTARTCODE
    logical, save :: STARTED = .false.
    integer :: IUNIT,IOS

    if (STARTED) return
    STARTED = .true.
    if (ORIGINALRESTARTCODE.ne.0) return
    open (newunit = IUNIT,file = 'CFIMdebug.txt',status = 'old',iostat = IOS)
    if (IOS.eq.0) close (unit = IUNIT,status = 'delete',iostat = IOS)
  end subroutine CFIM_DEBUG_FILE

end module FMCFIM_BC_MOD
