program dgebal_example
    implicit none
    character(len=1) :: job
    integer :: n, lda, ilo, ihi, info
    double precision, allocatable :: a(:,:), scale(:)
    
    ! Initialize a 4x4 matrix with two isolated columns
    n = 4
    lda = n
    job = 'P'  ! Permutation only
    allocate(a(lda,n), scale(n))

    ! Column-major matrix definition:
    a(:,1) = [1.0d0, 0.0d0, 0.0d0, 0.0d0]   ! Column 1 (non-isolated)
    a(:,2) = [0.0d0, 2.0d0, 0.0d0, 0.0d0]   ! Column 2 (isolated)
    a(:,3) = [3.0d0, 4.0d0, 5.0d0, 6.0d0]   ! Column 3 (non-isolated)
    a(:,4) = [0.0d0, 0.0d0, 0.0d0, 7.0d0]   ! Column 4 (isolated)

    print *, "Original matrix (column-major order):"
    call print_matrix(a, n, n)

    call dgebal(job, n, a, lda, ilo, ihi, scale, info)
    
    if (info == 0) then
        print *, "Matrix after permutation:"
        call print_matrix(a, n, n)
        print *, "ILO:", ilo
        print *, "IHI:", ihi
        print *, "Scaling factors (original column indices):", scale
    else
        print *, "Error in DGEBAL. Info:", info
    end if
    
    deallocate(a, scale)

contains
    subroutine print_matrix(mat, m, n)
        integer, intent(in) :: m, n
        double precision, intent(in) :: mat(m,n)
        integer :: i
        do i = 1, m
            print "(4f10.4)", mat(i,:)
        end do
    end subroutine print_matrix
end program dgebal_example
