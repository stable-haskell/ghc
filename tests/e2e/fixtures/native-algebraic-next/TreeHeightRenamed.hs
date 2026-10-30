data Grove a = Tip a | Fork (Grove a) (Grove a)

main = print (depth our_grove)
    where
      our_grove :: Grove Int
      our_grove =
        Fork (Fork (Tip 1) (Fork (Fork (Tip 1) (Tip 1)) (Tip 1)))
             (Fork (Tip 1) (Tip 1))


depth :: Grove a -> Int

depth (Tip _)       = 1
depth (Fork g1 g2)  = 1 + max (depth g1) (depth g2)
