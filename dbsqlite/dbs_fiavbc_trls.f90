!================================!
!   dbsqlite : dbs_fiavbc_trls   !
!================================!
! DBSQLITE $Id$
! Checked home of DBS_FIAVBC_TRLS (MOD11f). Internal callers import it from
! this module, so the compiler checks their arguments;
! dbsqlite/dbs_fiavbc_trls.f90 keeps the legacy external procedure.
module DBS_FIAVBC_TRLS_MOD
  use DB_TRANSACTION_MOD, only: DB_BEGIN, DB_COMMIT
  use DB_TEXT_MOD, only: SQL_TEXT
  implicit none
  private
  public :: DBS_FIAVBC_TRLS

contains

  subroutine DBS_FIAVBC_TRLS
    use DBS_FIAVBC_BINDTREE_MOD, only: DBS_FIAVBC_BINDTREE
    use DBSCASE_MOD, only: DBSCASE
    use VARCFG_MOD, only: CFG_MAXSP, CFG_MAXTP1, CFG_MAXTRE
    use ERRGRO_MOD, only: ERRGRO
    use DB_STATE_MOD, only: IOUTDBREF, IVBCTRELST, CASEID
    use ARRAYS_MOD, only: CFV, IDTREE, IND1, ISP, ITRE, ITRUNC, PROB, WK2, MCFV, SCFV, &
         &ABVGRD_BIO, MERCH_BIO, CUBSAW_BIO, ABVGRD_CARB, MERCH_CARB, CUBSAW_CARB, FOLI_BIO, &
         &FOLI_CARB
    use PLOT_MOD, only: NPLT, FIAJSP, JSP, PLNJSP, IPVEC, FINT, GROSPC
    use CONTRL_MOD, only: LFIANVB, ICYC, IREC2, ITRN, ISCT, IY, FINTM
    implicit none

    !     PURPOSE: TO OUTPUT THE FVS_FIAVBCTRELST TABLE TO THE DATABASE

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(len=8) :: TID
    character(len=8) :: CSPECIE1
    character(len=8) :: CSPECIE2
    character(len=8) :: CSPECIE3
    character(len=19) :: TBLNAME
    character(len=2000) :: SQLStmtStr
    integer :: I,IP,ITPLAB,iRet
    integer :: ISPC,I1,I2,I3,ColNumber
    integer :: IDCMP1,IDCMP2,ITRNK
    data IDCMP1,IDCMP2/10000000,20000000/
    real*8  :: P,DP,DCFV,DMCFV,DSCFV,DAGBIO,DMERCHBIO,DSAWBIO,DFOLIBIO,&
         &DAGCARB,DMERCHCARB,DSAWCARB,DFOLICARB

    logical :: OWNS_TRANSACTION
    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize,fsql3_bind_text,fsql3_reset

    !     IF TREEOUT IS NOT TURNED ON OR LFIANVB NOT ACTIVE, RETURN
    if (IVBCTRELST.eq.0) return
    if (.not.LFIANVB) then
       call ERRGRO(.true.,52)
       return
    end if

    call DBSCASE(1)

    TBLNAME = 'FVS_FIAVBC_TreeList'

    OWNS_TRANSACTION = DB_BEGIN(IoutDBref)
    iRet = fsql3_tableexists(IoutDBref,TRIM(TBLNAME)//CHAR(0))
    if (iRet.eq.0) then
       SQLStmtStr = 'CREATE TABLE ' // TRIM(TBLNAME) //&
            &' (CaseID text not null,'//&
            &'StandID text not null,'//&
            &'PtIndex int null,'//&
            &'ActPt int null,'//&
            &'Year int null,'//&
            &'TreeId text null,'//&
            &'TreeIndex int null,'//&
            &'SpeciesFVS text null,'//&
            &'SpeciesPLANTS text null,'//&
            &'SpeciesFIA text null,'//&
            &'TPA real null,'//&
            &'MortTPA real null,'//&
            &'DBH real null,'//&
            &'Ht real null,'//&
            &'EstHt real null,' //&
            &'TruncHt int null,'//&
            &'PctCr int null,'//&
            &'Cull real null,' //&
            &'WdldStem int null,' //&
            &'DecayCd int null,' //&
            &'CarbFrac real null,' //&
            &'TCuFt real null,'//&
            &'MCuFt real null,'//&
            &'SCuFt real null,'//&
            &'AbvGrdBio real null,'//&
            &'MerchBio real null,'//&
            &'SawBio real null,'//&
            &'FoliBio real null,' //&
            &'AbvGrdCarb real null,'//&
            &'MerchCarb real null,'//&
            &'SawCarb real null,'//&
            &'FoliCarb real null);'//CHAR(0)

       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          IVBCTRELST = 0
          iRet = DB_COMMIT(IoutDBref,OWNS_TRANSACTION)
          return
       end if
    end if

    write(SQLStmtStr,*)'INSERT INTO ',TBLNAME,&
         &' (CaseID,StandID,PtIndex,ActPt,Year,TreeId,TreeIndex,',& !1
         &'SpeciesFVS,SpeciesPLANTS,SpeciesFIA,',& !2
         &'TPA,MortTPA,DBH,Ht,EstHt, TruncHt,PctCr,',& !3
         &'Cull,WdldStem,DecayCd,CarbFrac,',& !4
         &'TCuFt,MCuFt,SCuFt,',& !5
         &'AbvGrdBio,MerchBio,SawBio,FoliBio,',& !6
         &'AbvGrdCarb,MerchCarb,SawCarb,FoliCarb) ',& !7
         &'VALUES (''',&
         &CASEID,''',''',SQL_TEXT(NPLT),''',?,?,',IY(ICYC+1),',?,?,',& !1
         &'?,?,?,',& !2
         &'?,?,?,?,?,?,?,',& !3
         &'?,?,?,?,',& !4
         &'?,?,?,',& !5
         &'?,?,?,?,',& !6
         &'?,?,?,?);' !7
    iRet = fsql3_prepare(IoutDBref,trim(SQLStmtStr)//CHAR(0))
    if (iRet .ne.0) then
       IVBCTRELST = 0
       iRet = DB_COMMIT(IoutDBref,OWNS_TRANSACTION)
       return
    end if

    !     SET THE TREELIST TYPE FLAG (LET IP BE THE RECORD OUTPUT COUNT).
    !     AND THE OUTPUT REPORTING YEAR.

    do ISPC = 1,CFG_MAXSP
       I1 = ISCT(ISPC,1)
       if (I1.ne.0) then
          I2 = ISCT(ISPC,2)
          do I3 = I1,I2
             I = IND1(I3)

             IP = ITRN
             ITPLAB = 1
             P = PROB(I) / GROSPC
             if (ICYC.gt.0) then
                DP = WK2(I)/ GROSPC
             else
                DP = 0.0
             end if

             !           TRANSLATE TREE IDS FOR TREES THAT HAVE BEEN COMPRESSED OR
             !           GENERATED THROUGH THE ESTAB SYSTEM.

             if (IDTREE(I) .gt. IDCMP1) then
                if (IDTREE(I) .gt. IDCMP2) then
                   write(TID,'(''CM'',I6.6)') IDTREE(I)-IDCMP2
                else
                   write(TID,'(''ES'',I6.6)') IDTREE(I)-IDCMP1
                end if
             else
                write(TID,'(I8)') IDTREE(I)
                TID = ADJUSTL(TID)
             end if

             !           SET TRUNCATED (TOPKILL) HEIGHT

             ITRNK = INT((ITRUNC(I)+5)/100)

             !           LOAD SPECIES CODES FROM FVS, PLANTS AND FIA ARRAYS.

             CSPECIE1 = JSP(ISP(I))
             CSPECIE2 = PLNJSP(ISP(I))
             CSPECIE3 = FIAJSP(ISP(I))

             ColNumber = 1
             iRet = fsql3_bind_int(IoutDBref,ColNumber,ITRE(I)) !PtIndex (Plot or point index)

             ColNumber = ColNumber+1
             iRet = fsql3_bind_int(IoutDBref,ColNumber,IPVEC(ITRE(I))) !ActPt

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,TID,&
                  &LEN_TRIM(TID)) !TreeID

             ColNumber = ColNumber+1
             iRet = fsql3_bind_int(IoutDBref,ColNumber,I) !TreeIndex

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,CSPECIE1,&
                  &LEN_TRIM(CSPECIE1)) !SpeciesFVS

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,CSPECIE2,&
                  &LEN_TRIM(CSPECIE2)) !SpeciesPLANTS

             ColNumber = ColNumber+1
             iRet = fsql3_bind_text(IoutDBref,ColNumber,CSPECIE3,&
                  &LEN_TRIM(CSPECIE3)) !SpeciesFIA

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,P) !TPA

             ColNumber = ColNumber+1
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DP) !MortTPA

             ! Shared numeric fields; retain writer-specific reporting above and below.
             call DBS_FIAVBC_BINDTREE(I,ITRNK,ColNumber,iRet)

             !           Add cubic volume outputs
             ColNumber = ColNumber+1
             DCFV = CFV(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DCFV) !TCuFt

             ColNumber = ColNumber+1
             DMCFV = MCFV(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DMCFV) !MCuFt

             ColNumber = ColNumber+1
             DSCFV = SCFV(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DSCFV) !SCuFt

             !           Add biomass and carbon outputs
             ColNumber = ColNumber+1
             DAGBIO = ABVGRD_BIO(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DAGBIO) !AbvGrdBio

             ColNumber = ColNumber+1
             DMERCHBIO = MERCH_BIO(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DMERCHBIO) !MerchBio

             ColNumber = ColNumber+1
             DSAWBIO = CUBSAW_BIO(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DSAWBIO) !SawBio

             ColNumber = ColNumber+1
             DFOLIBIO = FOLI_BIO(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DFOLIBIO) !FoliBio

             ColNumber = ColNumber+1
             DAGCARB = ABVGRD_CARB(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DAGCARB) !AbvGrdCarb

             ColNumber = ColNumber+1
             DMERCHCARB = MERCH_CARB(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DMERCHCARB) !MerchCarb

             ColNumber = ColNumber+1
             DSAWCARB = CUBSAW_CARB(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DSAWCARB) !SawCarb

             ColNumber = ColNumber+1
             DFOLICARB = FOLI_CARB(I)
             iRet = fsql3_bind_double(IoutDBref,ColNumber,DFOLICARB) !FoliCarb

             iRet = fsql3_step(IoutDBref)
             iRet = fsql3_reset(IoutDBref)
          end do
       end if
    end do

    !     FOR CYCLE 0 TREELIST, PRINT DEAD TREES WHICH WERE PRESENT IN
    !     THE INVENTORY DATA AT THE BOTTOM OF THE TREELIST.

    if (IVBCTRELST .eq.0) return
    if ((IREC2.ge.CFG_MAXTP1).or.(ITPLAB.eq.3).or.&
         &(ICYC.ge.1)) then
       iRet = fsql3_finalize(IoutDBref)
       iRet = DB_COMMIT(IoutDBref,OWNS_TRANSACTION)
       return
    end if

    do I = IREC2,CFG_MAXTRE

       P = (PROB(I) / GROSPC) / (FINT/FINTM)
       write(TID,'(I8)') IDTREE(I)
       TID = ADJUSTL(TID)

       !       SET TRUNCATED (TOPKILL) HEIGHT

       ITRNK = INT((ITRUNC(I)+5)/100)

       !       PUT PROB IN MORTALITY COLUMN
       DP = P
       P = 0.

       !       LOAD SPECIES CODES FROM FVS, PLANTS AND FIA ARRAYS.

       CSPECIE1 = JSP(ISP(I))
       CSPECIE2 = PLNJSP(ISP(I))
       CSPECIE3 = FIAJSP(ISP(I))

       ColNumber = 1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ITRE(I)) !PtIndex (Plot or point index)

       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IPVEC(ITRE(I))) !ActPt

       ColNumber = ColNumber+1
       iRet = fsql3_bind_text(IoutDBref,ColNumber,TID,&
            &LEN_TRIM(TID)) !TreeID

       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,I) !TreeIndex

       ColNumber = ColNumber+1
       iRet = fsql3_bind_text(IoutDBref,ColNumber,CSPECIE1,&
            &LEN_TRIM(CSPECIE1)) !SpeciesFVS

       ColNumber = ColNumber+1
       iRet = fsql3_bind_text(IoutDBref,ColNumber,CSPECIE2,&
            &LEN_TRIM(CSPECIE2)) !SpeciesPLANTS

       ColNumber = ColNumber+1
       iRet = fsql3_bind_text(IoutDBref,ColNumber,CSPECIE3,&
            &LEN_TRIM(CSPECIE3)) !SpeciesFIA

       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,P) !TPA

       ColNumber = ColNumber+1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DP) !MortTPA

       ! Shared numeric fields; retain writer-specific reporting above and below.
       call DBS_FIAVBC_BINDTREE(I,ITRNK,ColNumber,iRet)

       !       Add cubic volume outputs
       ColNumber = ColNumber+1
       DCFV = CFV(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DCFV) !TCuFt

       ColNumber = ColNumber+1
       DMCFV = MCFV(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DMCFV) !MCuFt

       ColNumber = ColNumber+1
       DSCFV = SCFV(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DSCFV) !SCuFt

       !       Add biomass and carbon outputs
       ColNumber = ColNumber+1
       DAGBIO = ABVGRD_BIO(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DAGBIO) !AbvGrdBio

       ColNumber = ColNumber+1
       DMERCHBIO = MERCH_BIO(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DMERCHBIO) !MerchBio

       ColNumber = ColNumber+1
       DSAWBIO = CUBSAW_BIO(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DSAWBIO) !SawBio

       ColNumber = ColNumber+1
       DFOLIBIO = FOLI_BIO(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DFOLIBIO) !FoliBio

       ColNumber = ColNumber+1
       DAGCARB = ABVGRD_CARB(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DAGCARB) !AbvGrdCarb

       ColNumber = ColNumber+1
       DMERCHCARB = MERCH_CARB(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DMERCHCARB) !MerchCarb

       ColNumber = ColNumber+1
       DSAWCARB = CUBSAW_CARB(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DSAWCARB) !SawCarb

       ColNumber = ColNumber+1
       DFOLICARB = FOLI_CARB(I)
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DFOLICARB) !FoliCarb

       iRet = fsql3_step(IoutDBref)
       iRet = fsql3_reset(IoutDBref)
    end do
    iRet = fsql3_finalize(IoutDBref)
    iRet = DB_COMMIT(IoutDBref,OWNS_TRANSACTION)

    return
  end subroutine DBS_FIAVBC_TRLS

end module DBS_FIAVBC_TRLS_MOD
