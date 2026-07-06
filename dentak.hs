import Data.List (elemIndex)
import Data.Char (isDigit)
import Text.Read (readMaybe)



floatcatch:: String -> [String]
floatcatch (x:xs) =if xs==[] then [[x],xs]
                    else    let f=floatcatch xs
                            in  case x of
                                c|c `elem` "({["->let a=kakkocatch (x:xs)
                                                        in case a of
                                                                Left n->[show (head n),drop (truncate (n!!1 :: Float)) xs]
                                                                _->["0","d"]
                                '-'->[x:head f,f!!1]
                                _->   case isDigit (head xs) of
                                                True ->  [x:head f,f!!1]
                                                False -> case head xs of
                                                                '.'->[x:head f,f!!1]
                                                                _ ->[[x],xs]

kakkocatch :: String -> Either [Float] Char
kakkocatch (x:xs) =
        case x of
                '(' ->  let a = elemIndex ')' xs
                        in case a of
                                Nothing->Right 'd'
                                Just n->case shori (take n xs) of
                                        Right s ->Right 'd'
                                        Left c -> Left[c,fromIntegral n+1::Float]
                '{' ->  let a = elemIndex '}' xs 
                                        in case a of
                                Nothing->Right 'd'
                                Just n->case shori (take n xs) of
                                        Right s ->Right 'd'
                                        Left c -> Left[c,fromIntegral n+1::Float]
                '[' ->  let a = elemIndex ']' xs 
                        in case a of
                                Nothing->Right 'd'
                                Just n->case shori (take n xs) of
                                        Right s ->Right 'd'
                                        Left c -> Left[c,fromIntegral n+1::Float]

kakezan:: (Float,Float,String) -> (Float,Float,String)
kakezan (x,y,[]) =(x,y,[])
kakezan (x,y,"d")=(0,0,"d")
kakezan (x,y,st) = let  tmp' =(floatcatch (tail st))
                        a= readMaybe (tmp'!!0) ::Maybe Float
                        next=tmp'!!1
                   in case a of
                        Just n -> case head st of
                                c|c `elem` "({[" -> kakezan(x*n,y,'*':next)
                                '*' -> kakezan(x*n,y,next)
                                '/' -> kakezan(x,y*n,next)
                                'd' ->(0,0,"d")
                                _->(x,y,st)
                        Nothing->(0,0,"d")

tashizan:: (Float,Float,String) -> (Float,Float,String)
tashizan (x,y,[])=(x,y,[])
tashizan (x,y,"d")=(0,0,"d")
tashizan (x,y,st) =let  tmp'=(floatcatch (tail st))
                        next=tmp'!!1
                        (b,next')=if next==[] then (read(tmp'!!0)::Float,[]) 
                        else   case readMaybe (tmp'!!0) ::Maybe Float of
                                Nothing ->(0,"d")
                                Just n->case head next of
                                        c|c `elem` "*/" -> let (tmp1,tmp2,tmp3) =kakezan(n,1,next) 
                                                        in (tmp1/tmp2,tmp3)
                                        d|d `elem` "({["-> let (tmp1,tmp2,tmp3) =kakezan(n,1,next)
                                                        in (tmp1/tmp2,tmp3)
                                        e|e `elem` "+-" -> (n,next)
                                        'd'->(0,"d")

                   in case head st of
                        '+' ->tashizan(x+b,y,next')
                        '-' ->tashizan(x,y+b,next')
                        _->(0,0,"d")


shori:: String -> Either Float Char
shori  nyuuryoku =
        let result = floatcatch nyuuryoku 
        in case result!!1 of
                "d"->Right 'd'
                []->Left (read (result!!0) ::Float)
                n->case head n of
                        c|c `elem` "-+"->let (a,b,st)=tashizan(read (result!!0) ::Float,0,result!!1)
                                         in case st=="d" of
                                                True->Right 'd'
                                                False->Left (a-b)
                        e|e `elem` "*/"->let    (a,b,st)=kakezan(read (result!!0) ::Float,1,result!!1)
                                                (a',b',st')=tashizan(a/b,0,st)
                                        in case st=="d" of
                                                True->Right 'd'
                                                False->Left (a'-b')
                        _->Right 'd'
                                         
                


main :: IO ()
main=do
        putStrLn "普通の電卓"
        putStrLn "=を入れずに計算式を入力してください\t"
        line <- getLine::IO String
        let shiki = concat (words line)
        case shori shiki of
                Left n -> putStrLn ("  =" ++ show n)
                _ -> putStrLn "普通の電卓っつってんだろ"