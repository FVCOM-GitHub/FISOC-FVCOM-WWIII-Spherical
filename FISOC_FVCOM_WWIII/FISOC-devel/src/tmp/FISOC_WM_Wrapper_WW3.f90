
!
! This is the ocean model spcific code for FISOC.  The main purpose is to transfer information 
! between ESMF structures and the WM's internal structures.
!

MODULE FISOC_WM_Wrapper
  
CONTAINS
  
  !--------------------------------------------------------------------------------------
  ! The first phase of initialisation is mainly to initialise the wave model, and access 
  ! grid and variable initial information.
  SUBROUTINE FISOC_WM_Wrapper_Init_Phase1(FISOC_config,vm,WM_ExpFB,WM_mesh,rc)
    

    first = .TRUE.

    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    CALL ESMF_ConfigGetAttribute(FISOC_config, WM_stdoutFile, label='WM_stdoutFile:', rc=rc)
    WRITE (WM_stdoutFile, "(a,I0)") TRIM(WM_stdoutFile), localPet
    OPEN(unit=WM_outputUnit, file=WM_stdoutFile, STATUS='REPLACE', ERR=101)

    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)
    IF ((verbose_coupling).AND.(localPet.EQ.0)) THEN
       msg = "Initialising WW3"
    END IF

    CALL ESMF_ConfigGetAttribute(FISOC_config, WM_configFile, label='WM_configFile:', rc=rc)

    ! We will pass an MPI communicator to WW3
    CALL FISOC_VM_MPI_Comm_dup(vm,mpic,rc=rc)
    CALL ESMF_VMBarrier(vm, rc=rc)

    !CALL SWAN_initialize(casename_opt=WM_configFile, MPI_COMM_opt=mpic)
!    CALL SWAN_initialize(MPI_COMM_opt=mpic)
!JQI    CALL InitializeP1
    !IF (localPet.EQ.0) THEN
    !   CALL WW3_initialize
    !END IF

    CALL SWAN2ESMF_mesh(FISOC_config,WM_mesh,vm,rc=rc)
    !CALL make_swan_mesh(FISOC_config,WM_mesh,vm,rc=rc)

    ! extract a list of required wave variables from the configuration object
    label = 'FISOC_WM_ReqVars:' ! the FISOC names for the vars
    CALL FISOC_getListFromConfig(FISOC_config, label, WM_ReqVarList,rc=rc)
    CALL FISOC_populateFieldBundle(WM_ReqVarList,WM_ExpFB,WM_mesh, &
         init_value=FISOC_missingData,                             &
         rc=rc)
    CALL getFieldDataFromWM(WM_ExpFB,FISOC_config,vm,rc=rc)
    RETURN
    
101 msg = "OM failed to open stdoutFile "//WM_stdoutFile
    CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
         line=__LINE__, file=__FILE__, rc=rc)
    CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
    
  END SUBROUTINE FISOC_WM_Wrapper_Init_Phase1
  
  
  !--------------------------------------------------------------------------------------
  SUBROUTINE FISOC_WM_Wrapper_Init_Phase2(FISOC_config,vm,WM_ImpFB,WM_ExpFB,rc)

    rc = ESMF_FAILURE
    
    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)

    CALL FISOC_ConfigDerivedAttribute(FISOC_config, OM2WM_init_vars, 'OM2WM_init_vars',rc=rc) 
    IF (OM2WM_init_vars) THEN
       CALL sendFieldDataToWM(WM_ImpFB,FISOC_config,vm,rc=rc)
    END IF
    
    CALL getFieldDataFromWM(WM_ExpFB,FISOC_config,vm,rc=rc)

  END SUBROUTINE FISOC_WM_Wrapper_Init_Phase2


  !--------------------------------------------------------------------------------------
  SUBROUTINE FISOC_WM_Wrapper_Run(FISOC_config,vm,WM_ExpFB,WM_ImpFB,rc_local)
    
    rc_local = ESMF_FAILURE
    
    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)
    IF (PRESENT(WM_ImpFB)) THEN       
       CALL sendFieldDataToWM(WM_ImpFB,FISOC_config,vm,rc=rc)
    END IF

    ! Get WM time interval (how long to run WM for) in seconds...
    CALL FISOC_ConfigDerivedAttribute(FISOC_config, WM_dt_sec, label='WM_dt_sec', rc=rc)
    WM_dt_sec_float = REAL(WM_dt_sec,ESMF_KIND_R8)

    ! ...convert to ESMF type...
    CALL ESMF_TimeIntervalSet(WM_dt, s=WM_dt_sec, rc=rc)
    ! ... use to create start and end times...
    interval_startTime = FISOC_time
    interval_endTime   = FISOC_time + WM_dt

    ! ... and convert these to character strings.
    CALL ESMF_TimeGet(interval_startTime, timeStringISOFrac=interval_startTime_char, rc=rc)
    CALL ESMF_TimeGet(interval_endTime, timeStringISOFrac=interval_endTime_char, rc=rc)
    
    IF (localPet.EQ.0) THEN
      WRITE (OM_outputUnit,*) 'FISOC is about to call SWAN run method, period (sec): ',WM_dt_sec_float
      WRITE (OM_outputUnit,*) 'FISOC is about to call SWAN start time: ',trim(interval_startTime_char)
      WRITE (OM_outputUnit,*) 'FISOC is about to call SWAN end   time: ',trim(interval_EndTime_char)
      IF ((verbose_coupling).AND.(localPet.EQ.0)) THEN
        msg = "Calling SWAN run method now."
        CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
             line=__LINE__, file=__FILE__, rc=rc)
      END IF
    END IF

    CALL ESMF_VMBarrier(vm, rc=rc)
!    CALL SWAN_run()
    CALL ESMF_VMBarrier(vm, rc=rc)
    IF (localPet.EQ.0) THEN
      WRITE (WM_outputUnit,*) 'FISOC has just called SWAN run method.'
    END IF
    
    IF (PRESENT(WM_ExpFB)) THEN
      CALL getFieldDataFromWM(WM_ExpFB,FISOC_config,vm,rc=rc)
    END IF
    
    IF ((verbose_coupling).AND.(localPet.EQ.0)) THEN
       PRINT*,""
       PRINT*,"******************************************************************************"
       PRINT*,"************         WM wrapper.  Run method.           **********************"
       PRINT*,"******************************************************************************"
       PRINT*,""

       IF ((PRESENT(WM_ExpFB)).AND.(.NOT.(PRESENT(WM_ImpFB)))) THEN
          PRINT*,"We have no new inputs for the WM from the WM.  We need to call the WM "
          PRINT*,"and record its output in the WM export field bundle."
       END IF

       IF ((PRESENT(WM_ExpFB)).AND.(PRESENT(WM_ImpFB))) THEN
          PRINT*,"We have new inputs for the WM from the WM in the WM import field bundle. "
          PRINT*,"We need to send these inputs to the WM, run one timestep, and record the WM "
          PRINT*,"outputs. "
       END IF
       
       IF ((.NOT.(PRESENT(WM_ExpFB))).AND.(PRESENT(WM_ImpFB))) THEN
          PRINT*,"We have new inputs for the WM from the WM in the WM import field bundle. "
          PRINT*,"We need to send these inputs to the WM and run one timestep. We do not "
          PRINT*,"need to collect WM outputs.  Just run the WM one timestep."
       END IF

       IF ((.NOT.(PRESENT(WM_ExpFB))).AND.(.NOT.(PRESENT(WM_ImpFB)))) THEN
          PRINT*,"We have no new inputs for the WM from the WM, and we do not need to "
          PRINT*,"collect WM outputs.  Just run the WM one timestep."
       END IF

    END IF

    rc_local = ESMF_SUCCESS
    
  END SUBROUTINE FISOC_WM_Wrapper_Run


  !--------------------------------------------------------------------------------------
  SUBROUTINE FISOC_WM_Wrapper_Finalize(FISOC_config,vm,rc)

    rc = ESMF_FAILURE


    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)
    IF ((verbose_coupling).AND.(localPet.EQ.0)) THEN
       PRINT*,""
       PRINT*,"******************************************************************************"
       PRINT*,"************       WM wrapper.  Finalise method.        **********************"
       PRINT*,"******************************************************************************"
       PRINT*,""
       PRINT*,"FISOC has taken care of clearing up ESMF types.  Here we just need to call the "
       PRINT*,"WM finalise method."
    END IF

    IF (localPet.EQ.0) THEN
       WRITE (WM_outputUnit,*) 'FISOC is about to call SWAN finalize.'
    END IF
!    CALL SWAN_finalize()
    IF (localPet.EQ.0) THEN
       WRITE (WM_outputUnit,*) 'FISOC has just called SWAN finalize.'
    END IF

    IF (localPet.EQ.0) THEN
       WRITE (WM_outputUnit,*) 'FISOC has just called SWAN finalize.'
    END IF

!    CLOSE(unit=WM_outputUnit, ERR=102)
    
    rc = ESMF_SUCCESS
    
    RETURN
    
102 msg = "WM failed to close stdoutFile"
    CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
         line=__LINE__, file=__FILE__, rc=rc)
    CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
    
  END SUBROUTINE FISOC_WM_Wrapper_Finalize
  

  !--------------------------------------------------------------------------------------
  ! update the fields in the wave export field bundle from the WM
  !--------------------------------------------------------------------------------------
  SUBROUTINE getFieldDataFromWM(WM_ExpFB,FISOC_config,vm,rc)

    rc = ESMF_FAILURE

    CALL ESMF_VMGet(vm, localPet=localPet, petCount=petCount, rc=rc)
    ! get a list of fields and their names from the WM export field bundle
    fieldCount = 0
    CALL ESMF_FieldBundleGet(WM_ExpFB, fieldCount=fieldCount, rc=rc)
    ALLOCATE(fieldList(fieldCount))
    CALL ESMF_FieldBundleGet(WM_ExpFB, fieldList=fieldList, rc=rc)
    
    fieldLoop: DO nn = 1,fieldCount
       
       CALL ESMF_FieldGet(fieldList(nn), name=fieldName, rc=rc)
       CALL ESMF_FieldGet(fieldList(nn), farrayPtr=ptr, rc=rc)
       
       ptr = FISOC_missingData

       SELECT CASE (TRIM(ADJUSTL(fieldName)))
       
       CASE ('WM_HS')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = HSC1(ownedNodeIds(ii))
         END DO
       CASE ('WM_DIR')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = DIRDEG1(ownedNodeIds(ii))
         END DO
       CASE ('WM_TPEAK')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = TPEAK(ownedNodeIds(ii))
         END DO
       CASE ('WM_TMBOT')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = Pwave_bot(ownedNodeIds(ii))
         END DO
       CASE ('WM_UBOT')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = Ub_swan(ownedNodeIds(ii))
         END DO
       CASE ('WM_WLEN')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = WLEN(ownedNodeIds(ii))
         END DO
       CASE ('WM_DIRBOT')
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = DIRBOT(ownedNodeIds(ii))
         END DO
       CASE ('WM_QB1') 
         DO ii = 1,SIZE(ptr)
!           ptr(ii) = QB1(ownedNodeIds(ii))
         END DO
       CASE DEFAULT
         msg = "ERROR: unknown variable: "//TRIM(ADJUSTL(fieldName))
         CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
              line=__LINE__, file=__FILE__, rc=rc)
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
         
       END SELECT
       
       IF (ASSOCIATED(ptr)) THEN
         NULLIFY(ptr)
       END IF
       
    END DO fieldLoop
    
    rc = ESMF_SUCCESS
    
  END SUBROUTINE GetFieldDataFromWM
  
  !--------------------------------------------------------------------------------------
  ! update the fields in the WM from the wave import field bundle
  !--------------------------------------------------------------------------------------
  SUBROUTINE sendFieldDataToWM(WM_ImpFB,FISOC_config,vm,rc)

    rc = ESMF_FAILURE

    CALL ESMF_VMGet(vm, localPet=localPet, petCount=petCount, rc=rc)
    ! get a list of fields and their names from the WM export field bundle
    fieldCount = 0
    CALL ESMF_FieldBundleGet(WM_ImpFB, fieldCount=fieldCount, rc=rc)
    ALLOCATE(fieldList(fieldCount))
    CALL ESMF_FieldBundleGet(WM_ImpFB, fieldList=fieldList, rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
    
    fieldLoop: DO nn = 1,fieldCount
      
      CALL ESMF_FieldGet(fieldList(nn), name=fieldName, rc=rc)
      IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
           line=__LINE__, file=__FILE__)) &
           CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
      
      IF (FISOC_OM2WM(fieldName,FISOC_config,rc=rc)) THEN

        CALL FISOC_ArrayRedistFromField(RH_ESMF2WW3,fieldList(nn),distgridWW3,ptr)
      
        SELECT CASE (TRIM(ADJUSTL(fieldName)))
         
       CASE ('OM_UU')
         !FLOW_UU(1:size(ptr)) = ptr
!         ADCIRC_UU2(1:size(ptr),1) = ptr
!         ADCIRC_UU2(1:size(ptr),2) = ptr
       CASE ('OM_VV')
         !FLOW_VV(1:size(ptr)) = ptr
!         ADCIRC_VV2(1:size(ptr),1) = ptr
!         ADCIRC_VV2(1:size(ptr),2) = ptr
       CASE ('OM_ETA')
         !FLOW_ETA(1:size(ptr)) = ptr
!         ADCIRC_ETA2(1:size(ptr),1) = ptr
!         ADCIRC_ETA2(1:size(ptr),2) = ptr
       CASE ('OM_HH')
!         ADCIRC_HH2(1:size(ptr)) = ptr
       CASE DEFAULT
         msg = "ERROR: unknown variable: "//TRIM(ADJUSTL(fieldName))
         CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
              line=__LINE__, file=__FILE__, rc=rc)
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
         
       END SELECT
 
       IF (ASSOCIATED(ptr)) THEN
         NULLIFY(ptr)
       END IF
 
     END IF
      
    END DO fieldLoop
    
    rc = ESMF_SUCCESS
    
  END SUBROUTINE SendFieldDataToWM
  


  !--------------------------------------------------------------------------------
  ! Extract the SWAN mesh information and use it to create an ESMF_mesh object
  SUBROUTINE SWAN2ESMF_mesh(FISOC_config,ESMF_SWANmesh,vm,rc)
  
    TYPE(ESMF_config),INTENT(INOUT)  :: FISOC_config
    TYPE(ESMF_mesh),INTENT(INOUT)    :: ESMF_SWANMesh
    TYPE(ESMF_VM),INTENT(IN)         :: vm
    INTEGER,INTENT(OUT),OPTIONAL     :: rc
    type(ESMF_DistGrid)      :: elementDistgrid, distgrid
    INTEGER                          :: ii, nn, IERR, k, j
    CHARACTER(len=ESMF_MAXSTR)       :: subroutineName = "SWAN2ESMF_mesh", WM_coords
    INTEGER,ALLOCATABLE              :: elemTypes(:), elemIds(:),elemConn(:), localNodeIDs(:)
    INTEGER,ALLOCATABLE              :: nodeIds(:),nodeOwners(:),nodeOwnersGL(:),nodeOwnersGL_recv(:)
    INTEGER,ALLOCATABLE              :: nodeMask(:),testids(:)
    REAL(ESMF_KIND_R8),ALLOCATABLE   :: nodeCoords(:) 
    INTEGER                          :: localPet, petCount 
    INTEGER                          :: SWAN_numNodes, SWAN_numElems 
    LOGICAL                          :: verbose_coupling
    integer                          :: nownv    ! number of vertices in own subdomain (without ghost vertices)
    integer, dimension(:), allocatable :: ivertp   ! vertex index of global grid in own subdomain (without ghost vertices)
    real   , dimension(:), allocatable :: xpl      ! user coordinates grid points (without ghost vertices)
    real   , dimension(:), allocatable :: ypl      ! user coordinates grid points (without ghost vertices)

  integer               :: mynp,myne
    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)


    CALL FISOC_ConfigDerivedAttribute(FISOC_config, WM_coords, label='WM_coords', rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)


    IF ((verbose_coupling).AND.(localPet.EQ.0)) THEN
       msg = "WW3 mesh: creating ESMF mesh structure"
       CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
            line=__LINE__, file=__FILE__, rc=rc)
    END IF
  
    !-------------------------------------------------------------------!
    ! Use swan grid variables directly, may need to use MODULE ALL_VARS
    ! and MODULE LIMS from SWAN library, see mod_main.F for details
    ! and module par for retreating  EGID NGID
!    SWAN_numNodes        = nverts
!    SWAN_numElems        = ncells
!TODO: just use FVCOM vars directly, no need for intermediate vars, i.e. remove FVCOM_numNodes etc

!    nownv = count(ivertg>0)
    !
    allocate(ivertp(nownv))
    allocate(   xpl(nownv))
    allocate(   ypl(nownv))

    ALLOCATE(localNodeIds(nownv))

    ALLOCATE(nodeIds(SWAN_numNodes))
    ALLOCATE(nodeCoords(SWAN_numNodes*2))
    ALLOCATE(nodeOwners(SWAN_numNodes))
    ALLOCATE(nodeMask(SWAN_numNodes))  
  
    ALLOCATE(elemIds(SWAN_numElems))
    ALLOCATE(elemConn(SWAN_numElems*3))
    ALLOCATE(elemTypes(SWAN_numElems))

!    ALLOCATE(nodeOwnersGL(nvertsg)) 
!    ALLOCATE(nodeOwnersGL_recv(nvertsg)) 

    ! Setup mask to avoid regridding ice variables in the open ocean.
    nodeMask = MASK_OPEN_OCEAN !without mask
    !DO ii = 1, FVCOM_numNodes
    !  IF (ISISFN(ii).EQ.OM_OPEN_OCEAN) nodeMask(ii) = MASK_OPEN_OCEAN
    !END DO
    !WHERE (ISISFN.EQ.OM_OPEN_OCEAN) nodeMask = MASK_OPEN_OCEAN

    ! Construct a global array of node owners in which an arbitrary decision is 
    ! taken about which partition boundary nodes should belong to.
    nodeOwnersGL = -1

    ! determine node number per subdomain
    !
    k = 0
!    do j = 1, nverts
!       if ( ivertg(j) > 0 ) then
!          k = k + 1
!          ivertp(k) = ivertg(j)
!!          xpl   (k) = xcugrd(j) + XOFFS
!!          ypl   (k) = ycugrd(j) + YOFFS
!          nodeOwnersGL(ivertp(k))=localPET
!          localNodeIds(k) = j
!       endif
!    enddo

    !DO nn=1,nownv
    !  nodeOwnersGL(ivertp(nn))=localPET
    !  localNodeIds(nn) = nn
    !END DO
!    CALL MPI_Allreduce(nodeOwnersGL,nodeOwnersGL_recv,nvertsg,MPI_INT,MPI_MAX,mpic,IERR)

    ! sanity check (we initialised owners to -1, but PET count starts at 0, so if it 
    ! works then all nodes should have been assigned an owner .GE. 0)
    IF (MINVAL(nodeOwnersGL_recv).LT.0) THEN
      msg = "ERROR: Some nodes not assigned owners"
      CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_ERROR, &
           line=__LINE__, file=__FILE__, rc=rc)
      CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
    END IF

    !populate nodeOwners from nodeOwnersGL
    DO ii = 1, SWAN_numNodes
!      nodeOwners(ii) = nodeOwnersGL_recv(int(abs(ivertg(ii))))
    END DO
    elemTypes         =  ESMF_MESHELEMTYPE_TRI

    IF(localPET.EQ.0)then
      open(1,file='nodeowners_swan.dat',status='replace')
         do ii=1,swan_numnodes
!           write(1,*)ii,int(abs(ivertg(ii))),nodeOwners(ii)
         end do
      close(1)
    endif
    
    ! loop over to get nodeIds nodeCoords
    DO ii = 1, SWAN_numNodes
       nn = (ii-1)*2
!       nodeIds(ii)      = int(abs(ivertg(ii)))
       
       SELECT CASE (WM_coords)

       CASE("spherical","Spherical","SPHERICAL")
          !CALL FISOC_MAPLL(nodeCoords(nn+1),nodeCoords(nn+2),LAT(ii),LON(ii))
!          nodeCoords(nn+1) = xcugrd(ii) + XOFFS
!          nodeCoords(nn+2) = ycugrd(ii) + YOFFS
       CASE DEFAULT
!          nodeCoords(nn+1) = xcugrd(ii) + XOFFS
!          nodeCoords(nn+2) = ycugrd(ii) + YOFFS

       END SELECT

    END DO

    ! loop over to get elemConn
    DO ii = 1, SWAN_numElems
       nn = (ii-1)*3
!       elemIds(ii)    = int(abs(icellg(ii)))
!       elemConn(nn+1) = kvertc(1,ii)
!       elemConn(nn+2) = kvertc(2,ii)
!       elemConn(nn+3) = kvertc(3,ii)
    END DO 

    ! get a list od node ids for the subset of nodes that are locally owned
    ! (to be used in mapping SWAN variables to ESMF fields)
    CALL FISOC_locallyOwnedNodes(localPet,localNodeIds,nodeOwners,ownedNodeIDs)

    SELECT CASE (WM_coords)

    CASE("spherical","Spherical","SPHERICAL")
       !----------------------------------------------------------------!       
       ! Create Mesh structure in 1 step
       ESMF_SWANMesh = ESMF_MeshCreate(parametricDim=2,spatialDim=2, &
            nodeIds=nodeIds, nodeCoords=nodeCoords,                   &
            nodeOwners=nodeOwners,                                    &
            nodeMask=nodeMask, elementIds=elemIds,                    &
            elementTypes=elemTypes, elementConn=elemConn,             &
            coordSys=ESMF_COORDSYS_SPH_DEG,                              &
            rc=rc)
    CASE DEFAULT
       !----------------------------------------------------------------!       
       ! Create Mesh structure in 1 step
       ESMF_SWANMesh = ESMF_MeshCreate(parametricDim=2,spatialDim=2, &
            nodeIds=nodeIds, nodeCoords=nodeCoords,                   &
            nodeOwners=nodeOwners,                                    &
            nodeMask=nodeMask, elementIds=elemIds,                    &
            elementTypes=elemTypes, elementConn=elemConn,             &
            coordSys=ESMF_COORDSYS_CART,                              &
            rc=rc)

    END SELECT

    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

   ! output mesh information from swan and esmf
    call ESMF_MeshGet(ESMF_SWANMesh,numOwnedNodes=mynp,numOwnedElements=myne,elementDistgrid=distgrid,rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
    allocate(testids(myne))
    call ESMF_DistGridGet(distgrid,localDE=0,seqIndexList=testids,rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
    print*,'localPET=',localPET, 'esmf   owned nodes,elements',mynp,myne
!    print*,'localPET=',localPET, 'swan owned nodes,elements',nownv,ncells
!    print*,'localPET=',localPET, 'swan   all nodes,elements',nverts,ncells
    !print*,'localPET=',localPET, 'elementIds',elemIds
    !print*,'localPET=',localPET, 'distgridElementIds',testids
    deallocate(testids)	

    CALL FISOC_CreateOneToManyRouteHandle(ESMF_SWANMesh,nodeIds(1:),RH_ESMF2WW3,distgridWW3,vm)

    DEALLOCATE(nodeIds)
    DEALLOCATE(nodeCoords)
    DEALLOCATE(nodeOwners)
    DEALLOCATE(nodeMask)
    
    DEALLOCATE(elemIds)
    DEALLOCATE(elemConn)
    DEALLOCATE(elemTypes)	

    !TODO: put this in PET logs
    print*,"FINISHED SWAN MESH CREATION"

  END SUBROUTINE SWAN2ESMF_mesh


  subroutine make_swan_grid(grid, rc)
!    use swcomm3
!    use m_genarr
    ! use swfld_mod               ! Sea land mask

    type(ESMF_Grid), intent(inout) :: grid
    integer, intent(out)         :: rc

    real(ESMF_KIND_R8), pointer :: double2dptr(:,:)
    integer(ESMF_KIND_I4), pointer :: int2dptr(:,:)


    ! MXC    [     0]  grid points in x-direction of computational grid
    ! MYC    [     0]  grid points in y-direction of computational grid
    ! Cartesian grid
!    grid = ESMF_GridCreateNoPeriDim(&
!         regdecomp=(/1,1/), &
!         maxIndex=(/mxc+1,myc+1/), &
!         coordSys=ESMF_COORDSYS_CART, & ! Cartesian coordinates (x,y not lat,lon)
!         coordDep1=(/1,2/), coordDep2=(/1,2/), & ! Use coordDep1=(/1,2/),coordDep2=(/1,2/) for curvilinear grids.
!         indexflag=ESMF_INDEX_GLOBAL, & ! Needed for using XGrid
!         name="swan:grid", rc=rc)

    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT) 

    ! Add coordiantes

    call ESMF_GridAddCoord(grid, &
         staggerloc=ESMF_STAGGERLOC_CENTER, rc=rc)

    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)  


    ! Set the grid coordinates...
    ! Assuming grid is center
    call ESMF_GridGetCoord(grid, coorddim=1, &
         staggerloc=ESMF_STAGGERLOC_CENTER, farrayPtr=double2dptr, rc=rc)

    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

    call ESMF_GridGetCoord(grid, coorddim=2, &
         staggerloc=ESMF_STAGGERLOC_CENTER, farrayPtr=double2dptr, rc=rc)

    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT) 
!    double2dptr(:,:) = ycgrid

    ! ! call ESMF_GridAddItem(grid, item=ESMF_GRIDITEM_MASK, &
    ! !      staggerloc=ESMF_STAGGERLOC_CENTER, rc=rc)
    ! ! ESMF_CHECK
    ! call ESMF_GridGetItem(grid,  &
    !      item=ESMF_GRIDITEM_MASK, staggerloc=ESMF_STAGGERLOC_CENTER, &
    !      fptr=int2dptr, rc=rc)
    ! ESMF_CHECK
    ! int2dptr(:,:) = mask



  end subroutine make_swan_grid


  subroutine make_swan_mesh(FISOC_config,mesh,vm, rc)
!    use SwanGridData, only    : nverts
!    use SwanGridobjects, only : cellid, &
!         celltype,                      &
!         cellv1,cellv2,cellv3,          &
!         faceid,                        &
!         facetype,                      &
!         facev1,facev2,                 &
!         fmarker,                       &
!         gridobject,                    &
!         verttype,                      &
!         vertx,verty
  
    TYPE(ESMF_config),INTENT(INOUT)  :: FISOC_config
    type(ESMF_Mesh), intent(inout) :: mesh
    TYPE(ESMF_VM),INTENT(IN)         :: vm
    integer, intent(out)         :: rc



    ! Grid administration

    ! Use the same variable names as in the ESMF docs
    ! Dimensions and counting

    ! Dimension of the topology of the Mesh. (E.g. a mesh constructed
    ! of squares would have a parametric dimension of 2, whereas a
    ! Mesh constructed of cubes would have one of 3.)
    integer                      :: parametricDim = 2
    ! The number of coordinate dimensions needed to describe the
    ! locations of the nodes making up the Mesh. For a manifold, the
    ! spatial dimesion can be larger than the parametric dim (e.g. the
    ! 2D surface of a sphere in 3D space), but it can't be smaller.
    integer                      :: spatialDim = 2

    integer                      :: numNodes
    integer                      :: numQuadElems
    integer                      :: numTriElems
    integer                      :: numTotElems

    ! Variables An array containing the physical coordinates of the
    ! nodes to be created on this PET. This input consists of a 1D
    ! array the size of the number of nodes on this PET times the
    ! Mesh's spatial dimension (spatialDim). The coordinates in this
    ! array are ordered so that the coordinates for a node lie in
    ! sequence in memory. (e.g. for a Mesh with spatial dimension 2,
    ! the coordinates for node 1 are in nodeCoords(0) and
    ! nodeCoords(1), the coordinates for node 2 are in nodeCoords(2)
    ! and nodeCoords(3), etc.).
    real(ESMF_KIND_R8), allocatable :: nodeCoords(:)

    ! An array containing the global ids of the nodes to be created on
    ! this PET. This input consists of a 1D array the size of the
    ! number of nodes on this PET.
    integer, allocatable         :: nodeIds(:)
    integer, allocatable         :: nodeOwners(:)

    ! An array containing the global ids of the elements to be created
    ! on this PET. This input consists of a 1D array the size of the
    ! number of elements on this PET.
    integer, allocatable         :: elementIds(:)

    ! An array containing the types of the elements to be created on
    ! this PET. The types used must be appropriate for the parametric
    ! dimension of the Mesh. Please see Section 29.2.1 for the list of
    ! options. This input consists of a 1D array the size of the
    ! number of elements on this PET.
    integer, allocatable         :: elementTypes(:)

    ! An array containing the indexes of the sets of nodes to be
    ! connected together to form the elements to be created on this
    ! PET. The entries in this list are NOT node global ids, but
    ! rather each entry is a local index (1 based) into the list of
    ! nodes which were created on this PET by the previous
    ! ESMF_MeshAddNodes() call. In other words, an entry of 1
    ! indicates that this element contains the node described by
    ! nodeIds(1), nodeCoords(1), etc. passed into the
    ! ESMF_MeshAddNodes() call on this PET. It is also important to
    ! note that the order of the nodes in an element connectivity list
    ! matters. Please see Section 29.2.1 for diagrams illustrating the
    ! correct order of nodes in a element. This input consists of a 1D
    ! array with a total size equal to the sum of the number of nodes
    ! in each element on this PET. The number of nodes in each element
    ! is implied by its element type in elementTypes. The nodes for
    ! each element are in sequence in this array (e.g. the nodes for
    ! element 1 are elementConn(1), elementConn(2), etc.).
    integer, allocatable         :: elementConn(:) ! 4*numQuadElems+3*numTriElems

    ! For coupling only these elements are supported.
    ! Cell types
    integer :: TRI = ESMF_MESHELEMTYPE_TRI
    integer :: QUAD = ESMF_MESHELEMTYPE_QUAD

    ! iters
    integer :: i,j,k


    INTEGER,ALLOCATABLE              :: nodeMask(:)
    CHARACTER(len=ESMF_MAXSTR)       :: subroutineName = "SWAN2ESMF_mesh", WM_coords
    INTEGER                          :: localPet, petCount 
    LOGICAL                          :: verbose_coupling

    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

    CALL ESMF_ConfigGetAttribute(FISOC_config, verbose_coupling, label='verbose_coupling:', rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)


    CALL FISOC_ConfigDerivedAttribute(FISOC_config, WM_coords, label='WM_coords', rc=rc)
    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)


    IF ((verbose_coupling).AND.(localPet.EQ.0)) THEN
       msg = "SWAN mesh: creating ESMF mesh structure"
       CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
            line=__LINE__, file=__FILE__, rc=rc)
    END IF


    !write(*,*) 'Step 1'
    ! Create a Mesh as a 3 step process (dims, nodes, elements)
    !mesh = ESMF_MeshCreate(parametricDim=2, spatialDim=2,    &
    !       coordSys=ESMF_COORDSYS_CART, & ! Cartesian coordinates (x,y not lat,lon)
    !       name="swan:mesh", rc=rc)

    !IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
    !     line=__LINE__, file=__FILE__)) &
    !     CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

    ! Create the nodes...

!    numNodes = size(gridobject%vert_grid)
    ! Fill the indices
    allocate(nodeIds(numNodes))
    forall (i=1:numNodes:1) nodeIds(i) = i

    ! nodeCoords=(/ xk(1), yk(1), xk(2), yk(2), ....
    allocate(nodeCoords(2*numNodes))
    do i=0,(numNodes-1)
!       nodeCoords((i*2)+1) = gridobject%vert_grid(i+1)%attr(VERTX) + XOFFS
!       nodeCoords((i*2)+2) = gridobject%vert_grid(i+1)%attr(VERTY) + YOFFS
    end do

    ! Set all nodes owned to pet0
    allocate(nodeOwners(numNodes))
    nodeOwners=localPET

    !write(*,*) 'Step 2'
    !call ESMF_MeshAddNodes(mesh, nodeIds, nodeCoords, nodeOwners, rc=rc)

    !IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
    !     line=__LINE__, file=__FILE__)) &
    !     CALL ESMF_Finalize(endflag=ESMF_END_ABORT)


    ! Let's define the elements

    ! Following example of the reference manual
!    numTotElems = size(gridobject%cell_grid)
    numQuadElems = 0
    numTriElems = 0
    ! This is almost similar to the VTK data structure
    allocate(elementTypes(numTotElems))
    allocate(elementIds(numTotElems))

    do i=1,numTotElems
!       select case(gridobject%cell_grid(i)%nov)
!       case(3)
!          elementTypes(i) = TRI
!          numTriElems = numTriElems + 1
!       case(4)
!          elementTypes(i) = QUAD
!          numQuadElems = numQuadElems + 1
!       case default
!          write(*,*) 'Assertion failed expecting elements of 3,4 nodes, got', gridobject%cell_grid(i)%nov, ' for ', i
!       end select
    end do

    ! check...
    if (.not. (numTriElems + numQuadElems) .eq. numTotElems) rc=10
    ! A list of all nodes (without the count that vtk uses)
    allocate(elementConn(4*numQuadElems+3*numTriElems))

    j = 1
    do i=1,numTotElems
!       if (.not. gridobject%cell_grid(i)%nov .eq. gridobject%cell_grid(i)%nof) then
!          write(*,*) 'Assertion equal failed (nov==nof) ', gridobject%cell_grid(i)%nov , gridobject%cell_grid(i)%nof, ' for cell ', i
!       end if

!       select case(gridobject%cell_grid(i)%nof)
!       case(3)
!          do k=1,gridobject%cell_grid(i)%nof
!             ! Get the first vertex of each face, that should make a triangle, assuming they're ordered.....
!             elementConn(j + (k-1)) = gridobject%cell_grid(i)%face(k)%atti(FACEV1)
!          end do
!          j = j+3
!       case(4)
!          do k=1,gridobject%cell_grid(i)%nof
!             ! Get the first vertex of each face, that should make a triangle, assuming they're ordered.....
!             elementConn(j + (k-1)) = gridobject%cell_grid(i)%face(k)%atti(FACEV1)
!          end do
!          j = j+4
!       case default
!          write(*,*) 'Assertion failed expecting elements of 3,4 nodes, got', gridobject%cell_grid(i)%nov, ' for ', i
!       end select
    end do

    ! Just the counters. (1 based)
    forall (i=1:numTotElems:1) elementIds(i) = i

    !write(*,*) 'Step 3'
    ! Now we have everything, let's add them
    !call ESMF_MeshAddElements(mesh, elementIds=elementIds, &
    !     elementTypes=elementTypes,&
    !     elementConn=elementConn,rc=rc)
    !!call ESMF_MeshAddElements(mesh, elementIds, elementTypes, elementConn, rc)
    !
    !IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
    !     line=__LINE__, file=__FILE__)) &
    !     CALL ESMF_Finalize(endflag=ESMF_END_ABORT)
       !----------------------------------------------------------------!       
       ! Create Mesh structure in 1 step
       mesh = ESMF_MeshCreate(parametricDim=2,spatialDim=2, &
            nodeIds=nodeIds, nodeCoords=nodeCoords,                   &
            nodeOwners=nodeOwners,                                    &
            elementIds=elementIds,                    &
            elementTypes=elementTypes, elementConn=elementConn,             &
            coordSys=ESMF_COORDSYS_CART,                              &
            rc=rc)

    IF (ESMF_LogFoundError(rcToCheck=rc, msg=ESMF_LOGERR_PASSTHRU, &
         line=__LINE__, file=__FILE__)) &
         CALL ESMF_Finalize(endflag=ESMF_END_ABORT)

    CALL FISOC_CreateOneToManyRouteHandle(mesh,nodeIds(1:),RH_ESMF2WW3,distgridWW3,vm)

    ! Cleanup...
    deallocate(nodeIds)
    deallocate(nodeCoords)
    deallocate(nodeOwners)
    deallocate(elementIds)
    deallocate(elementTypes) !
    deallocate(elementConn)

    ! And we're done.
  end subroutine make_swan_mesh

END MODULE FISOC_WM_Wrapper
