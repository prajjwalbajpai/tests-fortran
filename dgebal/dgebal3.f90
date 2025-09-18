program dgebal_example
    implicit none
    character(len=1) :: job
    integer :: n, lda, ilo, ihi, info
    double precision, allocatable :: a(:,:), scale(:)
    double precision, external :: dlamch
    
    ! Initialize a 3x3 matrix with extreme value disparities
    n = 3
    lda = n
    job = 'B'  ! Both permutation and balancing
    allocate(a(lda,n), scale(n))

    ! Column-major matrix definition with:
    ! - Column 1: Extremely large values
    ! - Column 2: Medium values
    ! - Column 3: Extremely small values
    a(:,1) = [1.0d30, 1.0d30, 1.0d30]
    a(:,2) = [1.0d0, 1.0d0, 1.0d0]
    a(:,3) = [1.0d-30, 1.0d-30, 1.0d-30]

    print *, "Original matrix:"
    call print_matrix(a, n, n)

    call dgebal(job, n, a, lda, ilo, ihi, scale, info)
    
    if (info == 0) then
        print *, "Matrix after balancing:"
        call print_matrix(a, n, n)
        print *, "ILO:", ilo
        print *, "IHI:", ihi
        print *, "Scaling factors:", scale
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
            print "(3ES25.16)", mat(i,:)
        end do
    end subroutine print_matrix
end program dgebal_example
