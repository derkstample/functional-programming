module TriTree where

data TriTree a = Empty | 
                 Leaf a | 
                 Node a a (TriTree a) (TriTree a) (TriTree a) 
                 deriving (Eq,Show)
                 
-- search: produces True if the value is stored in the TriTree and False otherwise.
-- parameters: 
--	Ord a => a : the value to search for
--	TriTree a : the tree to search
-- returns:
--	Bool : True if the value is stored in the TriTree and False otherwise
search :: Ord a => a -> TriTree a -> Bool
search _ Empty = False
search v (Leaf a) = v == a
search v (Node l r left mid right) |
	v == l || v == r = True |
	v < l = search v left |
	v <= r = search v mid |
	otherwise = search v right

-- insert: produces a new TriTree which contains the given value. The value is inserted into the TriTree in the correct location (based on the ordering of the type of the value). The resulting tree is not balanced.
-- parameters: 
--	Ord a => a : the value to insert
--	TriTree a : the tree to insert the value into
-- returns:
--	TriTree a : the resulting tree
insert :: Ord a => a -> TriTree a -> TriTree a
insert v Empty = Leaf v
insert v (Leaf a) =
	if v < a
	then Node v a Empty Empty Empty
	else Node a v Empty Empty Empty
insert v (Node l r left mid right) |
	v < l = Node l r (insert v left) mid right |
	v <= r = Node l r left (insert v mid) right |
	otherwise = Node l r left mid (insert v right)
	
-- insertList: produces a new TriTree which contains all of the values from the given list.
-- parameters:
--	Ord a => TriTree a : the tree to insert values into
--	Ord a => [a] : the list of values to insert
-- returns: 
--	TriTree a : the tree with values inserted
insertList :: Ord a => TriTree a -> [a] -> TriTree a
insertList t l	= foldr insert t l

-- identical: produces True if the two TriTrees are exactly identical and False otherwise.
-- parameters:
--	Eq a => TriTree a : the first input tree
--	Eq a => TriTree a : the second input tree
-- returns:
--	Bool : whether or not the trees are identical
identical :: Eq a => TriTree a -> TriTree a -> Bool
identical Empty Empty = True 
identical (Leaf a) (Leaf b) = a == b
identical (Node l1 r1 left1 mid1 right1) (Node l2 r2 left2 mid2 right2) =
	l1 == l2 && r1 == r2 &&
	identical left1 left2 &&
	identical mid1 mid2 &&
	identical right1 right2
identical _ _ = False -- anything not matching the previous cases cannot be identical!

-- treeMap: produces a new tree in which results from apply f to each value of stored in the TriTree.
-- parameters:
--	(a -> b) : the function to apply
--	TriTree a : the input tree
-- returns:
--	TriTree b : the result of applying f to the tree
treeMap :: (a -> b) -> TriTree a -> TriTree b
treeMap _ Empty = Empty
treeMap f (Leaf a) = Leaf (f a)
treeMap f (Node l r left mid right) =
	Node (f l) (f r) (treeMap f left) (treeMap f mid) (treeMap f right) -- build new tree after applying f to everything

-- treeFoldPreOrder: produces the result of using f to combine values in the TriTree. The left-most value in the node are processed first, then the right-most value in the node, and finally the left, middle, and right subtrees are processed.
-- parameters: 
--	(a -> b -> a) : the function to apply to the values in the tree
--	a : the initial value
--	TriTree b : the tree to apply f to
-- returns:
--	a : the combined image of f
treeFoldPreOrder :: (a -> b -> a) -> a -> TriTree b -> a
treeFoldPreOrder _ init Empty = init
treeFoldPreOrder f init (Leaf a) = f init a
treeFoldPreOrder f init (Node l r left mid right) =
	let v1 = f init l
	    v2 = f v1 r
	    v3 = treeFoldPreOrder f v2 left
	    v4 = treeFoldPreOrder f v3 mid
	in treeFoldPreOrder f v4 right

-- treeFoldInOrder: produces the result of using f to combine values in the TriTree. The values in the let subtree are processed first, then the left-most value, followed by the middle subtree, and then the right-most value, and then the right subtree.
-- parameters: 
--	(a -> b -> a) : the function to apply to the values in the tree
--	a : the initial value
--	TriTree b : the tree to apply f to
-- returns:
--	a : the combined image of f
treeFoldInOrder :: (a -> b -> a) -> a -> TriTree b -> a
treeFoldInOrder _ init Empty = init
treeFoldInOrder f init (Leaf a) = f init a
treeFoldInOrder f init (Node l r left mid right) =
	let v1 = treeFoldInOrder f init left
	    v2 = f v1 l
	    v3 = treeFoldInOrder f v2 mid
	    v4 = f v3 r
	in treeFoldInOrder f v4 right
	
-- treeFoldPostOrder: produces the result of using f to combine values in the TriTree. The values in the subtrees are processed first, followed by the left and right values stored in the node.
-- parameters: 
--	(a -> b -> a) : the function to apply to the values in the tree
--	a : the initial value
--	TriTree b : the tree to apply f to
-- returns:
--	a : the combined image of f
treeFoldPostOrder :: (a -> b -> a) -> a -> TriTree b -> a
treeFoldPostOrder _ init Empty = init
treeFoldPostOrder f init (Leaf a) = f init a
treeFoldPostOrder f init (Node l r left mid right) =
	let v1 = treeFoldPostOrder f init left
	    v2 = treeFoldPostOrder f v1 mid
	    v3 = treeFoldPostOrder f v2 right
	    v4 = f v3 l
	in f v4 r


-- removeElement: helper function for delete, remove a given element from a list in O(n)
-- parameters:
--	Eq a => a : value to remove
--	[a] : the input list
-- returns:
--	[a] : the list with the value removed
removeElement :: Eq a => a-> [a] -> [a]
removeElement _ [] = []
removeElement v l = foldr (\x acc -> if x == v then acc else x : acc) [] l

-- getList: helper function for delete, return the values in a TriTree in order 
-- parameters:
--	TriTree a : the input tree
-- returns:
--	[a] : the list of values, sorted in order
getList :: TriTree a -> [a]
getList t = treeFoldInOrder (\acc x -> acc ++ [x]) [] t

-- delete: produces a new TriTree where the given value has been removed from the TriTree (not balanced).
-- parameters:
--	Ord a => a : the value to remove
--	TriTree a : the tree to remove the value from
-- returns:
--	TriTree a : the new list
delete :: Ord a => a -> TriTree a -> TriTree a
delete v = (insertList Empty) . (removeElement v) . getList


-- i wanted to try buildTree, but honestly i think i'll pass
-- balancing it is really hard!