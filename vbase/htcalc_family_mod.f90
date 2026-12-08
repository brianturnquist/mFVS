!=============================================!
!   Compute potential height at a given age   !
!=============================================!
! OP, PN and WC share the height curves. WC uses different curves
! for a few species and a different operation order for Pacific silver fir.
! Source: pn/htcalc.f and wc/htcalc.f.
module HTCALC_FAMILY_MOD
  implicit none
  private
  public :: HTCALC_FAMILY

contains

  subroutine HTCALC_FAMILY(SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)
    use CONTRL_MOD, only: VARACD
    implicit none

    ! THIS ROUTINE CALCULATES A POTENTIAL HEIGHT GIVEN A SPECIES SITE AND
    ! AGE; IT IS USED TO CALCULATE POTENTIAL HEIGHT AND SITE, WHITE OAK IS NOT
    ! BASED DIRECTLY ON SI AND AGE, CALCULATED IN HTGF

    ! Variables
    logical :: DEBUG
    integer :: ISPC,JOSTND,CURVE
    logical :: COASTAL
    real    :: SM45,X2,X3,TERM,B,TERM2,B50,X1,Z,AZ,BZ
    real    :: HGUESS,AG,SINDX

    if (DEBUG)write(JOSTND,*)' IN HTCALC ISPC,SINDX,AG= ',&
         &ISPC,SINDX,AG

    ! GO TO A DIFFERENT POTENTIAL HEIGHT CURVE DEPENDING ON THE SPECIES

    COASTAL = VARACD.eq.'WC'
    CURVE = ISPC
    if (COASTAL) then
       select case (ISPC)
       case(16,18)
          CURVE = 17
       case(6)
          CURVE = 38
       end select
    end if

    select case (CURVE)

       ! PACIFIC SILVER FIR - HOYER, PNW-418
       ! SPECIES: SF

    case(1)
       SM45 = SINDX-4.5
       if (COASTAL) then
          HGUESS = (SM45  *&
               &(1.0 - EXP(-(0.0071839 + 0.0000571 * SM45 ) * AG))**&
               &1.39005&
               &/ (1.0 - EXP(-(0.0071839 + 0.0000571 * SM45 ) * 100.))**&
               &1.39005) + 4.5
       else
          HGUESS = (1.0 - EXP(-(0.0071839 + 0.0000571 * SM45 ) * AG))**&
               &1.39005 / (1.0 - EXP(-(0.0071839 + 0.0000571 * SM45 )&
               &* 100.))**1.39005
          HGUESS = HGUESS*SM45 + 4.5
       end if
       if (DEBUG)write(JOSTND,*)' HTCALC SF SM45,HGUESS= ',SM45,HGUESS

       ! WHITE & GRAND FIR - COCHRAN, PNW-252
       ! SPECIES: WF, GF

    case(2,3)
       ! Keep libgcc integer-power rounding: square factors, then multiply low bit first.
       X2 = -0.30935 + 1.2383*ALOG(AG) + 0.001762*(ALOG(AG))**4&
            &- 5.4E-6*((ALOG(AG))*(ALOG(AG))**8) + 2.046E-7*(((ALOG(AG))*(ALOG(AG))**2)*(ALOG(AG))**8)&
            &- 4.04E-13*((ALOG(AG))**2*((ALOG(AG))**8)**2)
       X3 = -6.2056 + 2.097*ALOG(AG) - 0.09411*(ALOG(AG))**2&
            &- 4.382E-5*(ALOG(AG))**7 + 2.007E-11*(((ALOG(AG))**8)**2)&
            &- 2.054E-17*((ALOG(AG))**8*((ALOG(AG))**8)**2)
       HGUESS = EXP(X2) - 84.93*EXP(X3) + (SINDX - 4.5)*EXP(X3)&
            &+ 4.5
       if (DEBUG)write(JOSTND,*)' HTCALC WF/GF X2,X3,HGUESS= ',&
            &X2,X3,HGUESS

       ! SUBALPINE FIR - ALEXANDER, RM-32
       ! SPECIES: AF, ES

    case(4,10)
       HGUESS = 4.5+((2.75780*SINDX**0.83312)*(1.0-EXP(-0.015701*AG))&
            &**(22.71944*SINDX**(-0.63557)))
       if (DEBUG)write(JOSTND,*)' HTCALC ES HGUESS= ',HGUESS

       ! RED FIR & CALIFORNIA - DOLPH, PSW-206
       ! SPECIES: RF

    case(5)
       TERM = AG*EXP(AG*(-0.0440853))*1.4151E-6
       B = SINDX*TERM - 3.0495E6*TERM*TERM + 5.72474E-4
       TERM2 = 50.0 * EXP(50.0*(-0.0440853)) * 1.4151E-6
       B50 = SINDX*TERM2 - 3.0495E6*TERM2*TERM2 + 5.72474E-4
       HGUESS = ((SINDX-4.5)*(1.0-EXP(-B*(AG**1.51744)))) /&
            &(1.0-EXP(-B50*(50.0**1.51744)))
       HGUESS = HGUESS+4.5
       if (DEBUG)write(JOSTND,*)' HTCALC RF TERM,B,TERM2,B50,HGUESS= ',&
            &TERM,B,TERM2,B50,HGUESS

       ! NOBLE FIR - HERMAN, PNW-243
       ! SPECIES: NF

    case(7)
       X1 = -564.38 + 22.25*(SINDX - 4.5) - 0.04995*(SINDX - 4.5)**2
       X2 = 6.80 + 2843.21*(SINDX - 4.5)**(-1) + 34735.54*&
            &(SINDX - 4.5)**(-2)
       HGUESS = 4.5 + (SINDX - 4.5)/(X1*(1.0/AG)**2 +&
            &X2*(1.0/AG) + 1.0 - 0.0001*X1 - 0.01*X2)
       if (DEBUG)write(JOSTND,*)' HTCALC NF X1,X2,HGUESS= ',X1,X2,HGUESS

       ! MISC. SPECIES - USE CURTIS, FOR. SCI. 20:307-316.  CURTIS CURVES
       ! ARE PRESENTED IN METRIC (3.2808 ?)
       ! BECAUSE OF EXCESSIVE HT GROWTH -- APPROX 30-40 FT/CYCLE, TOOK OUT
       ! THE METRIC MULTIPLIER. DIXON 11-05-92
       ! SPECIES: YC, RW, BM, WA, PB, GC, AS, CW, WJ, WB, KP, PY, DG, HT, CH, WI, OT

    case(8,17,21,23:27,29,31:37,39)
       HGUESS = (SINDX - 4.5) / ( 0.6192 - 5.3394/(SINDX - 4.5) +&
            &240.29*AG**(-1.4) + (3368.9/(SINDX-4.5))*AG**(-1.4))
       HGUESS = HGUESS + 4.5
       if (DEBUG)write(JOSTND,*)' HTCALC MISC HGUESS= ',HGUESS

       ! INCENSE CEDAR - BARRETT, PNW 232
       ! PONDEROSA PINE AND JEFFERY PINE USE BARRETT
       ! SPECIES: IC, JP, PP

    case(9,12,15)
       HGUESS = (128.8952205*(1.0 -EXP(-0.016959*AG))**1.23114)&
            &- ((-0.7864 + 2.49717*&
            &(1.0-EXP(-0.0045042*AG))**0.33022)*100.43)&
            &+ ((-0.7864 + 2.49717*(1.0-EXP(-0.0045042*AG))**&
            &0.33022)*(SINDX-4.5)) + 4.5
       if (DEBUG)write(JOSTND,*)' HTCALC IC/JP/PP HGUESS= ',HGUESS

       ! LODGEPOLE PINE USE DAHMS PNW 8
       ! SPECIES: LP

    case(11)
       HGUESS = SINDX*(-0.0968 + 0.02679*AG - 0.00009309*AG*AG)
       if (DEBUG)write(JOSTND,*)' HTCALC LP HGUESS= ',HGUESS

       ! SUGAR & WHITE PINE - CURTIS, PNW-423
       ! SPECIES: SP, WP

    case(13,14)
       HGUESS = (1.0-EXP(-EXP(-4.62536+1.346399*ALOG(AG)-135.354483/&
            &SINDX))) /&
            &(1.0-EXP(-EXP(-4.62536+1.346399*ALOG(100.)-135.354483/&
            &SINDX)))
       HGUESS = HGUESS*(SINDX-4.5)+4.5
       if (DEBUG)write(JOSTND,*)' HTCALC SP/WP HGUESS= ',HGUESS

       ! WESTERN HEMLOCK - WILEY, 1978
       ! SPECIES: WH

    case(19)
       Z = 2500./(SINDX-4.5)
       HGUESS = (AG*AG/(-1.7307 + 0.1394*Z + (-0.0616 + 0.0137*Z)*AG +&
            &(0.00192 + 0.00007*Z)*(AG*AG))) + 4.5
       if (DEBUG)write(JOSTND,*)' HTCALC WH Z,HGUESS= ',Z,HGUESS

       ! MOUNTAIN HEMLOCK - USE MEANS, UNPUBLISHED
       ! SPECIES: MH

    case(20)
       HGUESS = (22.8741 + 0.950234*SINDX)*(1.0 - EXP(-0.00206465*&
            &SQRT(SINDX)*AG))**(1.365566 + 2.045963/SINDX)
       HGUESS = (HGUESS + 1.37)*3.281
       if (DEBUG)write(JOSTND,*)' HTCALC MH HGUESS= ',HGUESS

       ! RED ALDER - HARRINGTON, PNW-358
       ! SPECIES: RA

    case(22)
       HGUESS = SINDX&
            &+ (59.5864 + 0.7953*SINDX)*(1.0-EXP((0.00194 -&
            &0.0007403*SINDX)*AG))**0.9198&
            &- (59.5864 + 0.7953*SINDX)*(1.0-EXP((0.00194 -&
            &0.0007403*SINDX)*20.0))**0.9198
       if (DEBUG)write(JOSTND,*)' HTCALC RA HGUESS= ',HGUESS

       ! SUBALPINE LARCH - COCHRAN, PNW-424
       ! SPECIES: LL

    case(30)
       HGUESS = 4.5 + 1.46897*AG + 0.0092466*AG*AG - 2.3957E-4*AG**3&
            &+ 1.1122E-6*AG**4 + (SINDX -4.5)*(-0.12528 + 0.039636*AG&
            &- 4.278E-4*AG*AG + 1.7039E-6*AG**3)&
            &- 73.57*(-0.12528 + 0.039636*AG - 4.278E-4*AG*AG&
            &+ 1.7039E-6*AG**3)
       if (DEBUG)write(JOSTND,*)' HTCALC LL HGUESS= ',HGUESS

       ! DOUGLAS FIR -- KING, WEYERHAUSER FOR RPT #8, 1966
       ! SPECIES: DF, WO

    case(16,28)
       Z = 2500./(SINDX-4.5)
       HGUESS = (AG*AG/(-0.954038 + 0.109757*Z + (5.58178E-2 +&
            &7.92236E-3*Z)*AG +&
            &(-7.33819E-4 + 1.97693E-4*Z)*(AG*AG))) + 4.5
       if (DEBUG) then
          if (COASTAL) then
             write(JOSTND,*)' HTCALC WO Z,HGUESS= ',Z,HGUESS
          else
             write(JOSTND,*)' HTCALC DF/WO Z,HGUESS= ',Z,HGUESS
          end if
       end if

       ! SITKA SPRUCE -- FARR, RES PAP PNW-326
       ! WESTERN RED CEDAR USE FARR
       ! SPECIES: SS, RC

    case(6,18)
       AZ = -0.2050542 + 1.449615*ALOG(AG) - 0.01780992*ALOG(AG)**3. +&
            &6.519748E-5*ALOG(AG)**5. - 1.095593E-23*ALOG(AG)**30.
       BZ = -5.611879 + 2.418604*ALOG(AG) - 0.2593110*ALOG(AG)**2 +&
            &1.351445E-4*ALOG(AG)**5.- 1.701139E-12*ALOG(AG)**16. +&
            &7.964197E-27*ALOG(AG)**36.
       HGUESS = 4.5 + EXP(AZ) - 86.43*EXP(BZ) + (SINDX-4.5)*EXP(BZ)
       if (DEBUG)write(JOSTND,*)' HTCALC SS/RC AZ,BZ,HGUESS= ',&
            &AZ,BZ,HGUESS

       ! BLANK SPECIES ISPC = 38
       ! FUTURE SPECIES

    case default
       HGUESS = 0.
       if (DEBUG)write(JOSTND,*)' HTCALC DEFAULT HGUESS= ',HGUESS

    end select

    if (DEBUG)write(JOSTND,*)' LEAVING HTCALC'

    return
  end subroutine HTCALC_FAMILY

end module HTCALC_FAMILY_MOD
