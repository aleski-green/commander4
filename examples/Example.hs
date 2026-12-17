import Commander4

main :: IO ()
main = do
  let task = "A local reading tracker with adding books and marking them finished."
  criteriaSet <- rubric 3 task
  assessment <- judge criteriaSet
    "Adding books is implemented and tested. Marking books finished is not implemented."
  putStrLn ("Total score: " ++ show (totalScore (value assessment)))
  _ <- export "reading-tracker-review.json" assessment
  pure ()
