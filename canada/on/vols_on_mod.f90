!======================!
!   canada/on : vols   !
!======================!
! CANADA-ON $Id$
! ON implementation of VOLS (SP12), renamed VOLS_ON. The ON BINDIMPL routine
! binds it to the dispatcher in dispatch/vols_mod.f90 when the program is
! loaded; callers use the dispatcher. The body is unchanged, except that its
! two NATCRS calls use the name ON's thirteen-argument NATCRS is dispatched
! under, NATCRS_ARGS13 (NATCRS_MOD).
module VOLS_ON_MOD
  implicit none
  private
  public :: VOLS_ON

contains

  subroutine VOLS_ON
    use ALGSLP_MOD, only: ALGSLP
    use PCTILE_MOD, only: PCTILE
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTRE
    use BRATIO_MOD, only: BRATIO
    use CFTOPK_MOD, only: CFTOPK
    use BFVOL_MOD, only: BFVOL
    use CFVOL_MOD, only: CFVOL
    use NATCRS_MOD, only: NATCRS_ARGS13, OBFVOL, OCFVOL
    use DBCHK_MOD, only: DBCHK
    use VOLKEY_MOD, only: VOLKEY
    use BFTOPK_MOD, only: BFTOPK
    use COMP_MOD, only: COMP
    use DIST_MOD, only: DIST
    use OUTCOM_MOD, only: IOSPAC, IOSPBV, IOSPCV, IOSPMC, OACC, OBFCUR, OMCCUR, OSPAC, OSPBV, &
         &OSPCV, OSPMC
    use METRIC_MOD, only: FT3TOM3
    use COEFFS_MOD, only: BFDEFT, BFLA0, BFLA1, CFDEFT, CFLA0, CFLA1
    use VOLSTD_MOD, only: BFMIND, BFTOPD
    use ARRAYS_MOD, only: BFV, CFV, DBH, DEFECT, DG, HT, HT2TD, IMC, IND, ISP, ITRUNC, NORMHT, &
         &PROB, WK1, WK3, WK5, MCFV
    use PLOT_MOD, only: KODFOR, FINT
    use CONTRL_MOD, only: VARACD, LBVOLS, LCVOLS, LSTART, ICYC, IREC2, ITRN, JOSTND, METHB, &
         &METHC, DBHMIN
    implicit none

    !  THIS SUBROUTINE CALCULATES TREE VOLUMES AND COMPUTES
    !  DISTRIBUTION AND COMPOSITION VECTORS FOR VOLUME AND ACCRETION.

    !  NATCRS, OCFVOL, AND OBFVOL ARE ENTRY POINTS IN SUBROUTINE
    !  **VARVOL**, WHICH IS VARIANT SPECIFIC.

    ! Common blocks
    include 'PRGPRM.f90'

    !  DIMENSIONS FOR INTERNAL VARIABLES.

    !  SPCCC -- TOTAL MERCH CUBIC VOLUME BY SPECIES AND TREE CLASS.
    !  SPCAC -- TOTAL MERCH CUBIC VOLUME ACCRETION BY SPECIES AND TREE CLASS.
    !  SPCMC -- MERCH SAWLOG CUBIC VOLUME BY SPECIES AND TREE CLASS.
    !  SPCBV -- MERCH SAWLOG BOARD VOLUME BY SPECIES AND TREE CLASS.

    !  THESE VALUES DO NOT INCLUDE CYCLE 0 DEAD TREES.
    !  IPASS=1 FOR LIVE TREES;  IPASS=2 FOR CYCLE 0 DEAD TREES.

    !  BTKFLG - LOGICAL VARIABLES TO INDICATE WHETHER THE VOLUME ESTIMATE
    !  CTKFLG   NEEDS TO BE ADJUSTED FOR TOPKILL OR NOT:
    !           BTKFLG FOR SAWLOG VOLUME (CUBIC AND BOARD FT)
    !           CTKFLG FOR CUBIC PULPWOOD VOLUME
    !           .TRUE.  = ADJUST ESTIMATE FOR TOPKILL
    !           .FALSE. = NO ADJUSTMENT NEEDED (ALREADY ACCOUNTED FOR).

    !  VN   = TOTAL MERCH CUBIC FOOT VOLUME (PULPWOOD + SAWLOG CUBIC)
    !  VM   = SAWLOG CUBIC FOOT VOLUME
    !  BBFV = SAWLOG BOARD FOOT VOLUME

    !   UPON EXITING THIS ROUTINE:
    !   CFV = CARRIES TOTAL MERCH VOLUME IN EASTERN VARIANTS.  THIS IS
    !         COMPOSED OF PULPWOOD CUBIC AND SAWLOG CUBIC.
    !   WK1 = CARRIES SAWLOG CUBIC FOOT VOLUME.
    !   BFV = CARRIES SAWLOG BOARD FOOT VOLUME.

    !   PULPWOOD CUBIC VOLUME IS CALCULATED AS CFV()-WK1().

    ! Variables
    integer :: DLIEQN,DLLMOD,FOREST
    logical :: DEBUG
    real    :: SPCCC(MAXSP,3),SPCAC(MAXSP,3),SPCBV(MAXSP,3),SPCMC(MAXSP,3)
    real    :: DBHCLS(9)
    integer :: I,J,IPASS,ILOW,IHI,ISPC,IT,IM,ICDF,IBDF
    real    :: P,D,H,BARK,D2H,VN,VM,VMAX,BBFV,TEMCFI,TEMVOL
    real    :: VOLCOR,PULPV,SCF
    logical :: TKILL,LCONE,BTKFLG,CTKFLG

    !  ON RETAINS ITS TWO CUBIC PRODUCTS. DO NOT PASS VMAX IN THE NEW
    !  SAWTIMBER-CUBIC SLOT OR SHIFT THE REMAINING TOP-KILL ARGUMENTS.

    !  INITIALIZE DBH CLASSES.

    data DBHCLS/0.0,5.0,10.0,15.0,20.0,25.0,30.0,35.0,40.0/

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'VOLS',4,ICYC)
    do J = 1,2
       do I = 1,CFG_MAXTRE
          HT2TD(I,J) = 0.
       end do
    end do
    if (ITRN.le.0) goto 2
    do I = 1,CFG_MAXSP
       do J = 1,3
          SPCCC(I,J) = 0.0
          SPCAC(I,J) = 0.0
          SPCMC(I,J) = 0.0
          SPCBV(I,J) = 0.0
       end do
    end do
    2 continue
    IPASS = 1
    ILOW = 1
    IHI = ITRN

    !  CALL VOLKEY TO PROCESS KEYWORDS USED TO CHANGE VOLUME STANDARDS AND
    !  EQUATIONS.

    call VOLKEY (DEBUG)
    if (ITRN.le.0) goto 205
    FOREST = KODFOR-900
    if (VARACD.eq.'SN')FOREST = (KODFOR-80000)/100

    !  ENTER TREE BY TREE LOOP TO CALCULATE VOLUMES AND COMPILE
    !  SUMMARY ARRAYS.

    !  I -- SUBSCRIPT TO TREE RECORD.
    !  P -- NUMBER OF TREES PER ACRE REPRESENTED BY TREE I.
    !  D -- DIAMETER OF TREE I.
    !  H -- HEIGHT OF TREE I.
    !  ISPC -- SPECIES OF TREE I.
    !  WK5 -- ARRAY CONTAINING TOTAL ANNUAL MERCH CUBIC VOLUME ACCRETION
    !    PER ACRE FOR EACH TREE.  THIS ARRAY IS NOT LOADED
    !    IF LSTART IS TRUE.
    !  VN -- USED TO TEMPORARILY STORE TOTAL MERCH CUBIC VOLUME FOR TREE I.

    10 continue
    do I = ILOW,IHI
       WK5(I) = 0.0
       P = PROB(I)
       if (P.le.0.0) go to 200
       ISPC = ISP(I)
       D = DBH(I)
       H = HT(I)

       !  INITIALIZE TOP KILL FLAG FOR NEXT TREE; IF TOPKILLED, ASSIGN H TO
       !  NORMHT.

       TKILL = H.ge.4.5.and. ITRUNC(I).gt.0
       if (TKILL) H = NORMHT(I)/100.0

       !  IF NOT INITIAL SUMMARY, ADD DG TO DBH; ASSIGN D2H.

       BARK = BRATIO(ISPC,D,H)
       if (.not.LSTART) D = D+DG(I)/BARK
       D2H = D*D*H

       !        TOTAL MERCH VOLUME SECTION               *

       !  INITIALIZE VOLUME ESTIMATES.

       VN = 0.
       VM = 0.
       VMAX = 0.
       SCF = 0.
       ! NATCRS AND THE NATIVE ON TAPER ROUTINES DO NOT RETURN A CONE FLAG.
       ! OTHER PROVIDERS MAY OVERRIDE THIS DEFAULT THROUGH THEIR ARGUMENT.
       LCONE = .false.
       if (DEBUG)write(JOSTND,*)' CUBIC SECTION, I,ISPC,METHC= ',&
            &I,ISPC,METHC(ISPC)

       !  CALCULATE TOTAL MERCH CUBIC VOLUME. CORRECT FOR TOP KILL IF NEEDED.

       IT = I
       if (METHC(ISPC).eq.6) then
          call NATCRS_ARGS13 (VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,&
               &CTKFLG,BTKFLG,IT)
       else if ((METHC(ISPC).eq.8).or.(METHC(ISPC).eq.5)) then
          call OCFVOL (VN,VM,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,LCONE,&
               &CTKFLG,IT)
       else
          call CFVOL (ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITRUNC(I),&
               &CTKFLG)
       end if
       if (CTKFLG .and. TKILL .and. VMAX .gt.0.) then
          ! OCFVOL'S BELOW-MINIMUM PLACEHOLDER IS NOT A MERCHANTABLE BOLE,
          ! AS IN THE SNAG REPAIR (FOUND_BUGS.md 46 AND 54).
          if (D.lt.DBHMIN(ISPC)) VM = 0.0
          call CFTOPK (ISPC,D,H,VN,VM,SCF,VMAX,LCONE,BARK,ITRUNC(I))
       end if

       !  LOAD WK1 WITH MERCH CUBIC SAWLOG VOLUME PER TREE.

       WK1(I) = VM

       !  SUMMARIZE VOLUME BY SPECIES AND TREE CLASS.  IF LSTART IS
       !  FALSE, LOAD WK5 AND SUMMARIZE ACCRETION BY SPECIES AND TREE
       !  CLASS. DO NOT DO THIS FOR CYCLE 0 DEAD TREES.

       if (IPASS .eq.2) go to 15
       IM = IMC(I)

       !  STORE LAST CYCLE CFV CORRECTED FOR DEFECT FOR USE LATER IN
       !  COMPUTING ACCRETION.

       TEMCFI = CFV(I)

       SPCCC(ISPC,IM) = SPCCC(ISPC,IM)+VN*P

       !  LOAD CFV WITH TOTAL CUBIC VOLUME PER TREE.
       !  WK1 CONTAINS THE MERCH CUBIC SAWLOG VOLUME PER TREE.

       15 continue
       CFV(I) = VN
       TEMVOL = CFV(I)-WK1(I)
       ICDF = DEFECT(I)/1000000
       if (CFV(I).gt.0.0.and. LCVOLS) then

          !       COMPUTE DEFECT CORRECTION FACTOR FOR CUBIC FOOT PULPWOOD VOLUME.
          !       TAKE LARGEST OF 1) INPUT CF DEFECT PERCENT, 2) COMPUTED LINEAR
          !       INTERPOLATION VALUE, OR 3) COMPUTED LOG-LINEAR MODEL VALUE.

          DLIEQN = NINT(ALGSLP(D,DBHCLS,CFDEFT(1,ISPC),9) * 100.)
          if (DLIEQN.gt.ICDF) ICDF = DLIEQN
          if (CFLA0(ISPC).eq.0.0.and. CFLA1(ISPC).eq.1.0) then
             VOLCOR = TEMVOL
          else
             VOLCOR = EXP(CFLA0(ISPC)+CFLA1(ISPC)*ALOG(TEMVOL))
          end if
          if (TEMVOL .eq.0.)go to 20
          DLLMOD = NINT(((TEMVOL-VOLCOR)/TEMVOL) * 100.)
          if (DLLMOD.gt.ICDF) ICDF = DLLMOD
          20 continue
          if (ICDF.gt.99) ICDF = 99
          if (ICDF.lt.0) ICDF = 0
       end if

       !        BOARD FOOT SAWLOG VOLUME SECTION         *

       !  COMPUTE SCRIBNER BOARD FOOT VOLUME TO A VARIABLE TOP FOR TREES
       !  OF MINIMUM MERCHANTABLE DBH AND LARGER.

       BFV(I) = 0.0
       IBDF = DEFECT(I)/10000 - (DEFECT(I)/1000000)*100
       if (D.lt.BFMIND(ISPC).or.D.le.BFTOPD(ISPC)) go to 150

       !   CALCULATE SCRIBNER BOARD FOOT VOLUME.
       !   NOTE: METHODS 6 AND 9 GIVE SAME ANSWERS IN EASTERN VARIANTS
       !         METHOD 9 IS FOR INTERNATIONAL BF VOLUMES, AND WE CURRENTLY
       !         DON'T RETURN THOSE FROM VARVOL IN THE EAST.

       if (DEBUG)write(JOSTND,*)' BOARD SECTION, I,ISPC,D,H,METHB= ',&
            &I,ISPC,D,H,METHB(ISPC)

       if (METHB(ISPC).eq.6.or. METHB(ISPC).eq.9) then
          if (METHC(ISPC).eq.6) then
             go to 100
          else
             call NATCRS_ARGS13 (VN,VM,BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,&
                  &CTKFLG,BTKFLG,IT)
          end if
       else if (METHB(ISPC).eq.8) then
          IT = I
          call OBFVOL (BBFV,ISPC,D,H,TKILL,BARK,ITRUNC(I),VMAX,LCONE,&
               &BTKFLG,IT)
       else
          call BFVOL (ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITRUNC(I),&
               &BTKFLG)
       end if

       !  CORRECT FOR TOPKILL IF NEEDED.
       !  LOAD BFV WITH SCRIBNER BOARD FOOT VOLUME CORRECTED FOR TOPKILL.

       100 continue
       if (BTKFLG .and. TKILL .and. VMAX .gt.0.)&
            &call BFTOPK (ISPC,D,H,BBFV,LCONE,BARK,VMAX,ITRUNC(I))

       !     TO TRICK THE PRINTING OF BOARD FOOT IN OUTPUT ROUTINES
       !     THAT EXPECT THE UNITS TO BE "FT3toM3" SCALED BY HA, DIVIDE
       !     THAT CONSTANT OUT HERE. THIS ONLY HAPPENS WHEN THE
       !     USER GIVES A BFVOLUME .NE. 8 (THE FVS-ON DEFAULT)

       if (METHB(ISPC).ne.8) then
          BFV(I) = BBFV / FT3toM3
       else
          BFV(I) = BBFV
       end if

       if (BFV(I).gt.0.0.and. LBVOLS) then

          !     COMPUTE DEFECT CORRECTION FACTOR FOR BOARD FOOT VOLUME.
          !     TAKE LARGEST OF 1) INPUT BF DEFECT PERCENT, 2) COMPUTED LINEAR
          !     INTERPOLATION BF VALUE, OR 3) COMPUTED LOG-LINEAR MODEL BF VALUE.

          DLIEQN = NINT(ALGSLP(D,DBHCLS,BFDEFT(1,ISPC),9) * 100.)
          if (DLIEQN.gt.IBDF)IBDF = DLIEQN
          if (BFLA0(ISPC).eq.0.0.and. BFLA1(ISPC).eq.1.0) then
             VOLCOR = BFV(I)
          else
             VOLCOR = EXP(BFLA0(ISPC)+BFLA1(ISPC)*ALOG(BFV(I)))
          end if
          DLLMOD = NINT(((BFV(I)-VOLCOR)/BFV(I)) * 100.)
          if (DLLMOD.gt.IBDF)IBDF = DLLMOD
          if (IBDF.gt.99)IBDF = 99
          if (IBDF.lt.0)IBDF = 0
       end if

       !  RESET NEGATIVE VOLUMES TO ZERO, ADJUST FOR DEFECT, AND COMPILE TOTAL.
       !  CONSIDER 99% DEFECT AS 100% DEFECT.
       !  AT THIS POINT:
       !     CFV = TOTAL MERCH CUBIC VOLUME (SAWLOG CUBIC + PULPWOOD CUBIC)
       !     WK1 = MERCH CUBIC SAWLOG VOLUME PER TREE
       !     BFV = MERCH BOARD SAWLOG VOLUME PER TREE
       !  DEFINE:
       !   PULPV = PULPWOOD VOLUME PER TREE

       150 continue
       if (BFV(I).lt.0.) BFV(I) = 0.
       if (CFV(I).lt.0.) CFV(I) = 0.
       if (WK1(I).lt.0.) WK1(I) = 0.
       PULPV = CFV(I)-WK1(I)

       !     CORRECT PULPWOOD CUBIC VOLUME FOR FORM AND DEFECT.
       !     CONSIDER 99% DEFECT AS 100% DEFECT.

       if (ICDF.lt.99) then
          PULPV = PULPV*(1.-FLOAT(ICDF)/100.)
       else
          PULPV = 0.
       end if

       !     CORRECT MERCHANTABLE BOARD FOOT VOLUME FOR FORM AND DEFECT.
       !     CONSIDER 99% DEFECT AS 100% DEFECT.

       if (IBDF.lt.99) then
          BFV(I) = BFV(I)*(1.-FLOAT(IBDF)/100.)
          WK1(I) = WK1(I)*(1.-FLOAT(IBDF)/100.)
       else
          BFV(I) = 0.
          WK1(I) = 0.
       end if

       !     RESET THE TOTAL MERCH CUBIC TO THE CORRECTED SUM
       !     AND COMPUTE ACCRETION

       CFV(I) = PULPV+WK1(I)
       MCFV(I) = WK1(I) ! READ BY THE SHARED CUTTING AND REPORT ROUTINES
       if (.not.LSTART) then
          if (TEMCFI.gt.CFV(I)) then
             WK5(I) = 0.
          else
             WK5(I) = (CFV(I)-TEMCFI)*P/FINT
          end if
          SPCAC(ISPC,IM) = SPCAC(ISPC,IM)+WK5(I)
       end if

       if (IPASS .eq.1) SPCBV(ISPC,IM) = SPCBV(ISPC,IM)+BFV(I)*P
       if (IPASS .eq.1) SPCMC(ISPC,IM) = SPCMC(ISPC,IM)+WK1(I)*P

       !  SET VALUES IN CODED DEFECT NUMBER TO INDICATE THE ACTUAL DEFECT
       !  PERCENTAGES APPLIED THIS CYCLE.
       !  DEFECT CODED AS 11223344, WHERE 11=INPUT MC DEFECT %, 22=INPUT BF
       !  DEFECT PERCENT, 33=MC DEFECT % USED THIS CYCLE, 44=BF DEFECT % USED
       !  THIS CYCLE.

       DEFECT(I) = ((DEFECT(I)/10000)*10000) + ICDF*100 + IBDF
       if (DEBUG)write(JOSTND,*)' IN VOLS, I= ',I,' DEFECT= ',DEFECT(I)

       !  PRINT DEBUG OUTPUT IF DESIRED

       if (.not.DEBUG) go to 200
       write(JOSTND,9000)I,VN,WK1(I),OMCCUR(7),OBFCUR(7),WK5(I),CFV(I),&
            &SPCAC(ISPC,1),SPCAC(ISPC,2),SPCAC(ISPC,3),SPCCC(ISPC,1),&
            &SPCCC(ISPC,2),SPCCC(ISPC,3),ISPC,D,H
       9000 format(' IN VOLS, I=',I4,' VN=',E15.6,' WK1=',E15.6,' OMCCUR=',&
            &E15.6,' OBFCUR=',E15.6,/,'  WK5=',E15.6,' CFV=',E15.6,&
            &' SPCAC=',3(E15.6,',')/'  SPCCC=',3(E15.6,','),' ISPC=',I2,&
            &' DBH=',E11.2,' NORMAL HT=',E11.2)

       !  END OF TREE LOOP.

       200 continue
    end do
    205 continue
    if (IPASS .eq.2) go to 250

    !  DETERMINE SPECIES-TREE CLASS COMPOSITION FOR ALL VOLUME STANDARDS.

    call COMP(OSPCV,IOSPCV,SPCCC)
    call COMP(OSPBV,IOSPBV,SPCBV)
    call COMP(OSPMC,IOSPMC,SPCMC)

    !  DETERMINE SPECIES-TREE CLASS COMPOSITION AND PERCENTILE POINTS IN
    !  THE DISTRIBUTION OF DIAMETERS FOR ANNUAL TOTAL CUBIC FOOT ACCRETION.
    !  BYPASS IF LSTART IS TRUE.

    if (LSTART) go to 210
    call COMP(OSPAC,IOSPAC,SPCAC)
    call PCTILE(ITRN,IND,WK5,WK3,OACC(7))
    call DIST(ITRN,OACC,WK3)
    210 continue

    !  CALCULATE VOLUMES FOR CYCLE 0 DEAD TREES.

    if (IREC2.gt. CFG_MAXTRE) go to 250
    IPASS = 2
    ILOW = IREC2
    IHI = CFG_MAXTRE
    go to 10

    !  END OF VOLS.

    250 continue
    return
  end subroutine VOLS_ON

end module VOLS_ON_MOD
