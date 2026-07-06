f :: (Eq t, Num t, Num a) => t -> a
f 0=0
f 1=1
f x=f (x-1)+f (x-2) 
main :: IO ()
main=do
    print $ f 1
    print $ f 2
    print $ f 3
    print $ f 4
    print $ f 5
    print $ f 6
    print $ f 7
    print $ f 8
    print $ f 9
    print $ f 10
