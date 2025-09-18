program test_dgebd2
    implicit none
    integer :: m, n, lda, info, i
    double precision, allocatable :: A(:,:), D(:), E(:), TAUQ(:), TAUP(:)
    external dgebd2

    ! Matrix size
    m = 4
    n = 3
    lda = m

    ! Allocate arrays
    allocate(A(lda,n), D(min(m,n)), E(min(m,n)-1), TAUQ(min(m,n)), TAUP(min(m,n)))

    ! Initialize A with example values
    A = reshape([ &
        1.0d0, 4.0d0, 7.0d0, 10.0d0, &
        2.0d0, 5.0d0, 8.0d0, 11.0d0, &
        3.0d0, 6.0d0, 9.0d0, 12.0d0 ], &
        shape(A), order=[2,1])  ! Fill column-wise

    print *, "Original matrix A:"
    call print_matrix(A, m, n)

    ! Reduce to bidiagonal form
    call dgebd2(m, n, A, lda, D, E, TAUQ, TAUP, info)

    if (info /= 0) then
        print *, "Error: DGEBRD2 returned info =", info
    else
        print *, "Matrix A after DGEBD2 (contains reflectors):"
        call print_matrix(A, m, n)
        print *, "Diagonal (D):", D
        print *, "Off-diagonal (E):", E
        print *, "TAUQ:", TAUQ
        print *, "TAUP:", TAUP
    end if

    deallocate(A, D, E, TAUQ, TAUP)

contains

    subroutine print_matrix(mat, rows, cols)
        integer, intent(in) :: rows, cols
        double precision, intent(in) :: mat(rows, cols)
        integer :: i
        do i = 1, rows
            print "(3f10.4)", mat(i,1:cols)
        end do
    end subroutine print_matrix

end program test_dgebd2
