program dgebal_example
    implicit none
    character(len=1) :: job
    integer :: n, lda, ilo, ihi, info
    double precision, allocatable :: a(:,:), scale(:)
    
    n = 3
    lda = n
    job = 'S'  ! Both permutation and scaling
    allocate(a(lda,n), scale(n))
    
    ! Original matrix:
    ! - Column 2 is isolated (all off-diagonal zeros)
    ! - Columns 1 and 3 have large/small values for scaling
    a(:,1) = [1,2,3]  ! Large norms
    a(:,2) = [0,0,0]    ! Isolated column
    a(:,3) = [4,5,6]    ! Small norms
    
    print *, "Original matrix (column-major order):"
    call print_matrix(a, n, n)
    
    call dgebal(job, n, a, lda, ilo, ihi, scale, info)
    
    if (info == 0) then
        print *, "Balanced matrix:"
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
            print "(3f15.4)", mat(i,:)
        end do
    end subroutine print_matrix
end program dgebal_example
