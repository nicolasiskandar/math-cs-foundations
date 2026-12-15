**Vector:** A quantity with both magnitude and direction; think of it as a point or arrow in space.

**Vector space:** A collection of vectors where you can add them and scale them, and still stay in the same collection.

**Subspace:** A smaller vector space sitting inside a bigger one, closed under addition and scalar multiplication.

**Basis:** A minimal set of vectors that can generate every vector in a space via linear combinations. The basis of a vector space is a set of linearly independent vectors that span the full space.

**Dimension:** The number of vectors in a basis; the "degrees of freedom" in the space.

Formal definition of Linearity (A function is linear if it satisfies):

- Additivity: $(\vec{v} + \vec{w})$ = L($\vec{v}$) + L($\vec{w}$)
    - If you add two vectors then apply the transformation gives the same result as applying the transformation then additing the transformed vectors
- Scaling: $(c\vec{v})$ = cL($\vec{v}$)
    - If you scale a vector then appy the transformation gives the same result as applying the transformation then scaling the transformed vector
    
    ⇒ Function Derivative is linear 
    

**Linear independence:** Vectors that can’t be written as combinations of each other.

**Linear combination:** A sum of vectors where each vector is multiplied by a scalar.

**Span:** All possible linear combinations of a set of vectors; the "space they cover."

**Linear transformation:** A function between vector spaces that preserves addition and scaling.

**Matrix:** A rectangular array representing a linear transformation or a system of vectors.

**Dot product (inner product in ℝⁿ):** Measures how much two vectors point in the same direction. Zero means the vectors are orthogonal. $\mathbf{u} \cdot \mathbf{v} = \|\mathbf{u}\|\|\mathbf{v}\|\cos\theta$. **Intuitively:** Take one vector, project it onto the direction of the other vector, then scale by the length of the second vector. It measures how much one vector "goes along" the other.

**Cross product (in ℝ³ only):** Produces a vector perpendicular to two input vectors, with length equal to the area of the parallelogram they span. Direction follows the right-hand rule.

**Eigenvector:** A vector whose direction is unchanged by a linear transformation.

**Eigenvalue:** The factor by which an eigenvector is stretched or shrunk.

**Eigenbasis:** A set of basis vectors which are also eigenvectors

**Inner product:** A generalized dot product; measures angle and length relationships between vectors.

**Orthogonal vectors:** Vectors at right angles; their inner product is zero.

**Rank:** The number of dimensions in the column space. The number of independent directions a matrix actually covers.

**Full rank:** Number of columns = rank

**Determinant:** A scalar summarizing how a matrix stretches or flips space. Measures how a transformation scales volume; zero means it squashes space into lower dimension.

**Inverse matrix:** A matrix that "undoes" another, returning vectors to their original state.

**Null space (kernel):** The set of all vectors that a matrix sends to zero. Think: "vectors that disappear under the transformation."

**Column space (image):** The set of all vectors a matrix can produce; all outputs of the linear transformation. The span of columns.

**Row space:** The span of the rows of a matrix; tells which directions in output space are "covered" by the rows.

**Rank-nullity theorem:** The dimension of the column space plus the dimension of the null space equals the number of columns; total directions = output directions + disappearing directions.

**Orthogonal complement:** All vectors perpendicular to a given subspace.

**Projection:** The "shadow" of a vector onto a subspace, closest vector in that subspace.

**Transpose:** Flip a matrix over its diagonal; rows become columns.

**Symmetric matrix:** A matrix equal to its transpose; geometrically, preserves certain angles.

**Orthogonal matrix:** A matrix whose columns (and rows) are perpendicular unit vectors; preserves lengths and angles.

**Diagonalization:** Expressing a matrix as a diagonal matrix in a basis of eigenvectors; simplifies understanding the transformation.

**Singular value decomposition (SVD):** Factorizes a matrix into rotations and scaling; reveals its geometric action completely.

**Trace:** Sum of diagonal entries; sum of eigenvalues; measures "total stretching along principal directions."

**Rules for vectors addition and scaling (Axioms):**

1. $\vec{u} + (\vec{v} + \vec{w}) = (\vec{u} + \vec{v}) + \vec{w}$
2. $\vec{v} + \vec{w} = \vec{w} + \vec{v}$
3. There is a vector 0 such that $0 + \vec{v} = \vec{v}$ for all $\vec{v}$
4. For every vector $\vec{v}$ there is a vector $-\vec{v}$ so that $\vec{v} + (-\vec{v})=0$
5. $a(b\vec{v}) = (ab)\vec{v}$
6. $1\vec{v} = \vec{v}$
7. $a(\vec{v}+\vec{w}) = a\vec{v} + a\vec{w}$
8. $(a+b)\vec{v} = a\vec{v} + b\vec{v}$
