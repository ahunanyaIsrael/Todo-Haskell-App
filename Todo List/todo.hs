import Data.Time

type Title = String

type Content = String

type IsComplete = Bool

data Priority = Red | Yellow | Green deriving (Show, Eq, Ord)

type Name = String

data Task = Task
  { title :: Title,
    content :: Content,
    isComplete :: IsComplete,
    date :: Day,
    priority :: Priority
  }
  deriving (Show)

data TodoList = TodoList {list :: [Task]} deriving (Show)

removeTaskFromList :: Name -> TodoList -> TodoList
instance Semigroup TodoList where
  (<>) (TodoList a) (TodoList b) = TodoList (a <> b)

removeTaskFromList n (TodoList xs)= 
  TodoList (filter (\task -> title task /= n) xs) --return a todo list of names that are not equal to the name

instance Monoid TodoList where
  mempty = TodoList []

instance Semigroup Task where
  (<>) (Task x y z v w) (Task g h j k l) =
    Task
      (x <> ", " <> g)
      (y <> ", " <> h)
      (z || j)
      (min v k)
      (max w l)

instance Monoid Task where
  mempty =
    Task
      { title = "",
        content = "",
        isComplete = False,
        date = ModifiedJulianDay 0,
        priority = Red
      }

addTask :: Title -> Content -> IsComplete -> Priority -> IO Task
addTask x y z v = do
  currentTime <- getCurrentTime
  let today = utctDay currentTime
  return $
    Task {title = x, content = y, isComplete = z, date = today, priority = v}

addTaskToList :: Task -> TodoList
addTaskToList x = TodoList  [x]

addNewTaskToList :: Task -> TodoList -> TodoList
addNewTaskToList x (TodoList xs) = TodoList (x : xs)

main :: IO ()
main = do
  firstTask <- addTask "Tutorial" "Creating a new Tutorial" False Red
  secondTask <- addTask "Task 2" "JHKJHK" True Yellow
  thirdTask <- addTask "Task 3" "Semigrouping" True Green

  let list1 = addTaskToList firstTask
  let list2 = addNewTaskToList secondTask list1
  let list3 = addNewTaskToList thirdTask list2
  
  -- print list3
  print $ removeTaskFromList "Task 3" list3
