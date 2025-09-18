program dlarfb_all_combinations
    implicit none
    integer, parameter :: m = 3, n = 3, k = 3
    integer, parameter :: ldv = 3, ldt = 3, ldc = 3, ldwork = 3
    integer :: i, j, case_num, ii, jj, kk, ll
    double precision :: V(ldv, k), T(ldt, k), C(ldc, n), WORK(ldwork, n)
    double precision :: V_orig(ldv, k), T_orig(ldt, k), C_orig(ldc, n), WORK_orig(ldwork, n)
    character :: SIDE, TRANS, DIRECT, STOREV
    character(len=1), dimension(2) :: sides_array, trans_array, directs_array, storevs_array
  
    external dlarfb
  
    ! ==== PARAMETER VALUES ====
    sides_array = ['L', 'R']           ! Left, Right
    trans_array = ['N', 'T']           ! No transpose, Transpose
    directs_array = ['F', 'B']         ! Forward, Backward
    storevs_array = ['C', 'R']         ! Column, Row
  
    ! ==== INITIALIZE V ====
    V = 0.0d0
    V(1,1) = 10.0d0
    V(2,1) = 20.0d0
    V(3,1) = 30.0d0
    V(1,2) = 40.0d0
    V(2,2) = 50.0d0
    V(3,2) = 60.0d0
    V(1,3) = 70.0d0
    V(2,3) = 80.0d0
    V(3,3) = 90.0d0
  
    ! ==== INITIALIZE T ====
    T = 0.0d0
    do i = 1, k
      T(i,i) = 1.0d0 * i
    end do
  
    ! ==== INITIALIZE C ====
    do i = 1, m
      do j = 1, n
        C(i,j) = 10.0d0 * i + j
      end do
    end do
  
    ! ==== INITIALIZE WORK ====
    WORK = 0.0d0
  
    ! ==== SAVE ORIGINAL VALUES ====
    V_orig = V
    T_orig = T
    C_orig = C
    WORK_orig = WORK
  
    case_num = 0
  
    ! ==== LOOP OVER ALL COMBINATIONS ====
    do ii = 1, 2  ! sides
      SIDE = sides_array(ii)
      do jj = 1, 2  ! trans
        TRANS = trans_array(jj)
        do kk = 1, 2  ! directs
          DIRECT = directs_array(kk)
          do ll = 1, 2  ! storevs
            STOREV = storevs_array(ll)
            
            case_num = case_num + 1
            
            ! ==== RESTORE ORIGINAL VALUES ====
            V = V_orig
            T = T_orig
            C = C_orig
            WORK = WORK_orig
            
            print *, '=========================================='
            print *, 'CASE ', case_num, ': SIDE=', SIDE, ' TRANS=', TRANS, ' DIRECT=', DIRECT, ' STOREV=', STOREV
            print *, '=========================================='
            
            ! ==== PRINT INPUT MATRICES ====
            call print_matrix_orders('V (input)', V, ldv, k)
            call print_matrix_orders('T (input)', T, ldt, k)
            call print_matrix_orders('C (input)', C, m, n)
            call print_matrix_orders('WORK (initial)', WORK, ldwork, n)
            
            ! ==== APPLY DLARFB ====
            call dlarfb(SIDE, TRANS, DIRECT, STOREV, m, n, k, V, ldv, T, ldt, C, ldc, WORK, ldwork)
            
            ! ==== PRINT OUTPUT MATRICES ====
            call print_matrix_orders('C (after DLARFB)', C, m, n)
            call print_matrix_orders('WORK (after DLARFB)', WORK, ldwork, n)
            print *, ''
            
          end do
        end do
      end do
    end do
  
  contains
  
    !-----------------------------------------
    subroutine print_matrix_orders(name, A, rows, cols)
    character(len=*), intent(in) :: name
    integer, intent(in) :: rows, cols
    double precision, intent(in) :: A(rows, cols)
    integer :: i, j
  
    print *, '==== ', trim(name), ' ===='
  
    ! 1. Linear memory (row-major assumption)
    print *, '-- Linear memory (row-major assumed):'
    do i = 1, rows
      do j = 1, cols
        write(*,'(F20.2)', advance='no') A(i,j)
      end do
    end do
    write(*,*)
  
    ! 2. Linear memory (col-major assumed)
    print *, '-- Linear memory (col-major assumed):'
    do j = 1, cols
      do i = 1, rows
        write(*,'(F20.2)', advance='no') A(i,j)
      end do
    end do
    write(*,*)
  
    ! 3. Actual matrix 3x3 view (row by row)
    print *, '-- Actual matrix (row-by-row):'
    do i = 1, rows
      do j = 1, cols
        write(*,'(F20.2)', advance='no') A(i,j)
      end do
      write(*,*)
    end do
  
  end subroutine print_matrix_orders
  
    !-----------------------------------------
  
  end program dlarfb_all_combinations
  