module Main where

import           Evaluator
import           Parser
import           Stdlib
import           Types
import           Paths_df

import           Control.Applicative
import           Control.Exception
import           Control.Monad
import           Control.Monad.State.Lazy
import           Control.Monad.Trans.Either hiding (hoistMaybe)
import           Control.Monad.Trans.Maybe
import           Data.Char
import           Data.Foldable
import           Data.List
import qualified Data.Map                   as M
import           System.Environment
import           System.Exit
import           System.IO

comment :: Parser ()
comment = do
  string ";"
  Parser.many (sat (/= '\n') "Expected newline.")
  return ()

junk :: Parser ()
junk = do
  Parser.many (spaces <|> comment)
  return ()

listParser :: Parser [Atom]
listParser = do
    char '('
    junk
    r <- Parser.many (atomParser <* junk)
    char ')'
    junk
    pure r

numParser :: Parser Int
numParser = read <$> many1 (sat isNumber "Expected a number.")

strParser :: Parser String
strParser = do
    let f c = c /= '(' && c /= ')'
    Parser.many1 (sat (\c -> f c && not (isSpace c)) "Unreachable.")

atomParser :: Parser Atom
atomParser = fmap Quote (char '\'' *> parse) <|> parse
  where parse = Num  <$> numParser
          <|>   listToCons <$> listParser
          <|>   Str  <$> strParser

programParser :: Parser Atom
programParser = junk *> fmap listToCons (Parser.many (atomParser <* junk)) <* junk


main :: IO ()
main = do
    args <- getArgs
    let fn = filter (not . isPrefixOf "-") args
    let nothing = hoistMaybe Nothing
    let check name = case find (== name) args of Just _ -> True; Nothing -> False

    let repl      = check "-repl"
    let trace     = check "-trace"
    let traceAll  = check "-traceall"
    let putAst    = check "-ast"
    let globalSym = check "-definitions"
    let debug     = check "-debug"

    stdlib <- getDataFileName "stdlib.df" >>= readFile
    code <- Control.Exception.try $ fmap concat (traverse readFile fn) :: IO (Either IOException String)
    res <- runMaybeT
      (do
          code <- case code of
                    Left e -> do liftIO $ putStrLn $ "Could not open file: " ++ show e; nothing
                    Right code -> pure $ stdlib ++ "\n" ++ code
          let (ps, res) = runParser programParser code
          if null (st_str ps)
            then return ()
            else liftIO $ putStrLn $ "Unexpected string at end:\n " ++ show (st_str ps)
          (res, state) <- case res of
            Left e -> do
                liftIO $ putStrLn "Syntax error :)"; liftIO $ print e; nothing
            Right ast -> liftIO $ do
                when putAst (print ast)
                putStrLn ""
                a <- runStateT (runEitherT (traverse evaluator (consToList ast)))
                          (initState { traceFlag = if trace || traceAll then Trace else None })
                pure a
                
          a <- case res of
            Left a -> do
                liftIO $ putStrLn "Error when interpreting,"
                if traceAll
                  then liftIO $ putStrLn a
                  else do
                    -- TODO: Assuming error message is 2 lines and rest is trace.
                    liftIO $ putStrLn $ unlines (let l = lines a
                                         in if length l > 10
                                            then take 6 l ++ ["..."] ++ drop (length l - 4) l
                                            else l
                                       )
                    liftIO $ putStrLn $ "Pass '-traceall' to show full trace."
                nothing
            Right a -> do
                pure a
          liftIO $ putStrLn "Completed evaluation successfully!"
          when globalSym $ liftIO $ putStrLn "Globally bound symbols: " >> printDefinitions state
          liftIO $ putStrLn ""
          liftIO $ putStr "Results: "
          if null a then liftIO (putStrLn "nil") else liftIO $ print (last a)
          liftIO $ putStr "Output: "
          case M.lookup "output" (definitions state) of
            Just ((_, Str a):_) -> liftIO $ putStrLn a
            Just ((_, b@(Cons _ _)):_) -> traverse_ (liftIO . print) (consToList b)
            Just ((_, a):_)     -> liftIO $ print a
            Nothing             -> liftIO $ putStrLn "None"
          liftIO $ when repl
            (do
              putStrLn ""
              help
              putStrLn "Entering repl:"
              replLoop state
              putStrLn "Quitting.")
        )
    if res == Nothing then exitFailure else pure ()

printDefinitions :: ProgramState -> IO ()
printDefinitions s = void
  $ M.traverseWithKey
  (\k v ->
      putStr k >> putStr " -> " >>
      print (snd $ foldl' (\(acc, a) (elem, b) -> if acc >= elem then (acc, a) else (elem, b)) (-1, Nil) v)
  ) (definitions s)

help :: IO ()
help = putStrLn "Help"
       >> putStrLn ":q or :quit  - exit"
       >> putStrLn ":clear       - remove all definitions and trace"
       >> putStrLn ":definitions - display all bounded symbols"
       >> putStrLn ":trace       - display (unreadable) trace"
       >> putStrLn ":help        - display this message"

replLoop :: ProgramState -> IO ()
replLoop state = do
    putStr "λ> "
    hFlush stdout
    inp <- getLine
    case inp of
      ":q"           -> pure ()
      ":quit"        -> pure ()
      ":clear"       -> putStrLn "Clearing all definitions" >> replLoop initState
      ":definitions" -> printDefinitions state >> replLoop state
      ":trace"       -> traverse_ print (trace state) >> replLoop state
      ":help"        -> help >> replLoop state
      _ -> do
          let (ps, res) = runParser programParser inp
          if null (st_str ps) then pure () else putStrLn ("Warning, could not parse: " ++ st_str ps)
          (case res of
             Right ast -> do
                 (res, nstate) <- runStateT (runEitherT (traverse evaluator (consToList ast))) state
                 case res of
                   Left s  -> putStr "Error: " >> putStrLn s >> return state
                   Right s -> traverse_ print s >> return nstate
             Left a -> putStrLn "Syntax error in input, retry." >> return state
            ) >>= replLoop
