import Base

def greeting() -> String:
  "Hello " ++ "world!"

def main() -> IO(Unit):
  IO.print(greeting())
