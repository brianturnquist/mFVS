!======================!
!   canada/bc : vols   !
!======================!
! CANADA-BC $Id$
! BC implementation of VOLS (SP12), renamed VOLS_BC. The BC BINDIMPL routine
! binds it to the dispatcher in dispatch/vols_mod.f90 when the program is
! loaded; callers use the dispatcher. The body is unchanged.
module VOLS_BC_MOD
  implicit none
  private
  public :: VOLS_BC

contains

  subroutine VOLS_BC
    use ALGSLP_MOD, only: ALGSLP
    use PCTILE_MOD, only: PCTILE
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTRE
    use BRATIO_MOD, only: BRATIO
    use CFTOPK_MOD, only: CFTOPK
    use CFVOL_MOD, only: CFVOL
    use DBCHK_MOD, only: DBCHK
    use EXECON_MOD, only: ECVOL
    use VOLKEY_MOD, only: VOLKEY
    use COMP_MOD, only: COMP
    use DIST_MOD, only: DIST
    use OUTCOM_MOD, only: IOSPAC, IOSPBV, IOSPCV, IOSPMC, OACC, OBFCUR, OMCCUR, OSPAC, OSPBV, &
         &OSPCV, OSPMC
    use COEFFS_MOD, only: CFDEFT, CFLA0, CFLA1
    use VOLSTD_MOD, only: BFMIND, BFTOPD, LOGDIA, LOGVOL
    use ARRAYS_MOD, only: BFV, CFV, DBH, DEFECT, DG, HT, HT2TD, IMC, IND, ISP, ITRUNC, NORMHT, &
         &PROB, WK1, WK3, WK5, MCFV
    use PLOT_MOD, only: FINT
    use CONTRL_MOD, only: LCVOLS, LSTART, ICYC, IREC2, ITRN, JOSTND, METHC
    implicit none

    !  THIS SUBROUTINE CALCULATES TREE VOLUMES TO THREE MERCHANTABILITY
    !  STANDARDS, AND COMPUTES DISTRIBUTION AND COMPOSITION VECTORS FOR
    !  TOTAL CUBIC VOLUME AND ACCRETION.  TOTAL CUBIC FOOT VOLUME AND
    !  MERCHANTABLE CUBIC FOOT VOLUME ARE COMPUTED IN **CFVOL**,
    !  **NATCRS**, OR **OCFVOL**.  BOARD FOOT VOLUME IS COMPUTED IN
    !  **BFVOL**, **NATCRS**, OR **OBFVOL**.  ADJUSTMENTS ARE MADE FOR
    !  TOP DAMAGE AS APPROPRIATE.  ALL VOLUMES ARE THEN ADJUSTED FOR
    !  DEFECT.

    !  NATCRS, OCFVOL, AND OBFVOL ARE ENTRY POINTS IN SUBROUTINE
    !  **VARVOL**, WHICH IS VARIANT SPECIFIC.

    ! Common blocks
    include 'PRGPRM.f90'

    !  DIMENSIONS FOR INTERNAL VARIABLES.

    !  SPCCC -- TOTAL CUBIC VOLUME BY SPECIES AND TREE CLASS.
    !  SPCAC -- TOTAL CUBIC VOLUME ACCRETION BY SPECIES AND TREE CLASS.
    !  SPCMC -- MERCH CUBIC VOLUME BY SPECIES AND TREE CLASS.
    !  SPCBV -- MERCH BOARD VOLUME BY SPECIES AND TREE CLASS.

    !  THESE VALUES DO NOT INCLUDE CYCLE 0 DEAD TREES.
    !  IPASS=1 FOR LIVE TREES;  IPASS=2 FOR CYCLE 0 DEAD TREES.

    !  BTKFLG - LOGICAL VARIABLES TO INDICATE WHETHER THE VOLUME ESTIMATE
    !  CTKFLG   NEEDS TO BE ADJUSTED FOR TOPKILL OR NOT.
    !           BTKFLG FOR BOARD FOOT VOLUME
    !           CTKFLG FOR CUBIC FOOT VOLUME
    !           .TRUE.  = ADJUST ESTIMATE FOR TOPKILL
    !           .FALSE. = NO ADJUSTMENT NEEDED (ALREADY ACCOUNTED FOR).

    ! Variables
    integer :: DLIEQN,DLLMOD
    logical :: DEBUG
    real    :: SPCCC(MAXSP,3),SPCAC(MAXSP,3),SPCBV(MAXSP,3),SPCMC(MAXSP,3)
    real    :: DBHCLS(9),P,D,H,BARK
    real    :: D2H,VM,VN,VMAX,VOLCOR,SCF
    integer :: I,J,IPASS,ILOW,IHI,ISPC,IT,IM,ICDF
    logical :: TKILL,LCONE,CTKFLG

    !  BC HAS NO SEPARATE SAWTIMBER-CUBIC PRODUCT. KEEP ITS CORRECTION
    !  ZERO AND CHECK THE COMPLETE TOP-KILL CONTRACT (FOUND_BUGS.md 54).

    !  INITIALIZE DBH CLASSES.

    data DBHCLS/0.0,5.0,10.0,15.0,20.0,25.0,30.0,35.0,40.0/

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'VOLS',4,ICYC)
    do J = 1,2
       do I = 1,CFG_MAXTRE
          HT2TD(I,J) = 0.
       end do
    end do
    if (ITRN.gt.0) then
       do I = 1,CFG_MAXSP
          do J = 1,3
             SPCCC(I,J) = 0.0
             SPCAC(I,J) = 0.0
             SPCMC(I,J) = 0.0
             SPCBV(I,J) = 0.0
          end do
       end do
    end if
    IPASS = 1
    ILOW = 1
    IHI = ITRN

    !  CALL VOLKEY TO PROCESS KEYWORDS USED TO CHANGE VOLUME STANDARDS AND
    !  EQUATIONS.

    call VOLKEY (DEBUG)
    do J = 1,CFG_MAXSP
       if (BFMIND(J).lt.2.0) BFMIND(J) = 2.0
       if (BFTOPD(J).lt.2.0) BFTOPD(J) = 2.0
    end do

    if (ITRN.le.0) goto 205

    !  ENTER TREE BY TREE LOOP TO CALCULATE VOLUMES AND COMPILE
    !  SUMMARY ARRAYS.

    !  I -- SUBSCRIPT TO TREE RECORD.
    !  P -- NUMBER OF TREES PER ACRE REPRESENTED BY TREE I.
    !  D -- DIAMETER OF TREE I.
    !  H -- HEIGHT OF TREE I.
    !  ISPC -- SPECIES OF TREE I.
    !  WK5 -- ARRAY CONTAINING TOTAL ANNUAL CUBIC VOLUME ACCRETION
    !    PER ACRE FOR EACH TREE.  THIS ARRAY IS NOT LOADED
    !    IF LSTART IS TRUE.
    !  VN -- USED TO TEMPORARILY STORE TOTAL CUBIC VOLUME FOR TREE I.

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

       !              CUBIC VOLUME SECTION               *

       !  INITIALIZE VOLUME ESTIMATES.

       VN = 0.0
       VM = 0.0
       VMAX = 0.0
       SCF = 0.0
       LCONE = .false.
       if (DEBUG)write(JOSTND,*)' CUBIC SECTION, I,ISPC,METHC= ',&
            &I,ISPC,METHC(ISPC)

       !  CALCULATE TOTAL CUBIC FOOT VOLUME. CORRECT FOR TOP KILL IF NEEDED.

       IT = I
       call CFVOL (ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITRUNC(I),&
            &CTKFLG)
       if (CTKFLG .and. TKILL .and. VMAX .gt.0.)&
            &call CFTOPK (ISPC,D,H,VN,VM,SCF,VMAX,LCONE,BARK,ITRUNC(I))

       !  LOAD WK1 WITH MERCH CUBIC VOLUME PER TREE.

       WK1(I) = VM

       !  SUMMARIZE VOLUME BY SPECIES AND TREE CLASS.  IF LSTART IS
       !  FALSE, LOAD WK5 AND SUMMARIZE ACCRETION BY SPECIES AND TREE
       !  CLASS. DO NOT DO THIS FOR CYCLE 0 DEAD TREES.

       if (IPASS .eq.2) go to 15
       IM = IMC(I)
       if (.not.LSTART) then
          if (CFV(I).gt.VN) then
             WK5(I) = 0.
          else
             WK5(I) = (VN-CFV(I))*P/FINT
          end if
          SPCAC(ISPC,IM) = SPCAC(ISPC,IM)+WK5(I)
       end if
       SPCCC(ISPC,IM) = SPCCC(ISPC,IM)+VN*P

       !  LOAD CFV WITH TOTAL CUBIC VOLUME PER TREE.

       15 continue
       CFV(I) = VN

       !  SEI VARIANT -- SUMMARIZE MERCH AND JUMP TO NEXT RECORD

       if (METHC(ISPC) .eq.4) then
          SPCMC(ISPC,IM) = SPCMC(ISPC,IM)+WK1(I)*P
          goto 200
       end if

       ICDF = DEFECT(I)/1000000
       if (WK1(I).gt.0.0.and. LCVOLS) then

          !       COMPUTE DEFECT CORRECTION FACTOR FOR CUBIC FOOT VOLUME.
          !       TAKE LARGEST OF 1) INPUT CF DEFECT PERCENT, 2) COMPUTED LINEAR
          !       INTERPOLATION VALUE, OR 3) COMPUTED LOG-LINEAR MODEL VALUE.

          DLIEQN = NINT(ALGSLP(D,DBHCLS,CFDEFT(1,ISPC),9) * 100.)
          if (DLIEQN.gt.ICDF) ICDF = DLIEQN
          if (CFLA0(ISPC).eq.0.0.and. CFLA1(ISPC).eq.1.0) then
             VOLCOR = WK1(I)
          else
             VOLCOR = EXP(CFLA0(ISPC)+CFLA1(ISPC)*ALOG(WK1(I)))
          end if
          DLLMOD = NINT(((WK1(I)-VOLCOR)/WK1(I)) * 100.)
          if (DLLMOD.gt.ICDF) ICDF = DLLMOD
          if (ICDF.gt.99) ICDF = 99
          if (ICDF.lt.0) ICDF = 0
       end if

       !        CORRECT MERCHANTABLE CUBIC VOLUME FOR FORM AND DEFECT.
       !        CONSIDER 99% DEFECT AS 100% DEFECT.

       if (ICDF.lt.99) then
          WK1(I) = WK1(I)*(1.-FLOAT(ICDF)/100.)
       else
          WK1(I) = 0.
       end if
       MCFV(I) = WK1(I) ! READ BY THE SHARED CUTTING AND REPORT ROUTINES
       if (IPASS .eq.1) SPCMC(ISPC,IM) = SPCMC(ISPC,IM)+WK1(I)*P

       !  CALL ECON EXTENSION TO PROCESS VOLUME INFORMATION

       if (WK1(I) .gt.0.0) call ECVOL(IT,LOGDIA,LOGVOL,.true.)

       !           BOARD VOLUME SECTION                  *

       !  RESET NEGATIVE VOLUMES TO ZERO AND COMPILE TOTAL.

       BFV(I) = 0.0
       if (IPASS .eq.1) SPCBV(ISPC,IM) = SPCBV(ISPC,IM)+BFV(I)*P

       !     Board feet not computed in this variant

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
  end subroutine VOLS_BC

end module VOLS_BC_MOD
