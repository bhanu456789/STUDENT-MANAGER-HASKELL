data Student = Student Int String Int deriving (Show)

-- Grade calculation
grade :: Int -> String
grade m
  | m >= 90 = "A"
  | m >= 75 = "B"
  | m >= 50 = "C"
  | otherwise = "Fail"

-- Display a single student
displayStudent :: Student -> IO ()
displayStudent (Student r n m) =
  putStrLn (show r ++ " | " ++ n ++ " | Marks: " ++ show m ++ " | Grade: " ++ grade m)

-- Display all students
displayAll :: [Student] -> IO ()
displayAll = mapM_ displayStudent

-- Add student
addStudent :: [Student] -> IO [Student]
addStudent students = do
  putStrLn "Enter Roll Number:"
  r <- readLn
  putStrLn "Enter Name:"
  n <- getLine
  putStrLn "Enter Marks:"
  m <- readLn
  let newStudent = Student r n m
  return (students ++ [newStudent])

-- Search student by roll number
searchStudent :: [Student] -> IO ()
searchStudent students = do
  putStrLn "Enter Roll Number to Search:"
  r <- readLn
  let result = filter (\(Student roll _ _) -> roll == r) students
  if null result
     then putStrLn "Student not found"
     else displayAll result

-- Show passed students
showPassed :: [Student] -> IO ()
showPassed students =
  displayAll (filter (\(Student _ _ m) -> m >= 50) students)

-- Show failed students
showFailed :: [Student] -> IO ()
showFailed students =
  displayAll (filter (\(Student _ _ m) -> m < 50) students)

-- Calculate average marks
averageMarks :: [Student] -> IO ()
averageMarks students = do
  if null students
     then putStrLn "No students available."
     else do
       let marksList = [m | Student _ _ m <- students]
       let avg = fromIntegral (sum marksList) / fromIntegral (length marksList)
       putStrLn ("Average Marks: " ++ show avg)

-- Menu system
menu :: [Student] -> IO ()
menu students = do
  putStrLn "\n===== Student Record Manager ====="
  putStrLn "1. Add Student"
  putStrLn "2. View All Students"
  putStrLn "3. Search Student by Roll Number"
  putStrLn "4. Show Passed Students"
  putStrLn "5. Show Failed Students"
  putStrLn "6. Calculate Average Marks"
  putStrLn "7. Exit"

  putStrLn "Enter your choice:"
  choice <- readLn

  case choice of
    1 -> do
      newList <- addStudent students
      menu newList

    2 -> do
      displayAll students
      menu students

    3 -> do
      searchStudent students
      menu students

    4 -> do
      showPassed students
      menu students

    5 -> do
      showFailed students
      menu students

    6 -> do
      averageMarks students
      menu students

    7 -> putStrLn "Exiting program..."

    _ -> do
      putStrLn "Invalid choice"
      menu students

-- Main function
main :: IO ()
main = do
  putStrLn "Welcome to Student Record Manager"
  menu []
