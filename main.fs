//
// F# program to ...
//
// Name: Levell
//
// Original author: Prof. Joe Hummel
// Modified by: Ellen Kidane, Shanon Reckinger, Mark Hodges
//

//
// explode:
//
// Given a string s, explodes the string into a list of characters.
// Example: explode "apple" => ['a';'p';'p';'l';'e']
//
let explode (S:string) = 
  List.ofArray (S.ToCharArray())

//
// implode
//
// The opposite of explode --- given a list of characters, returns
// the list as a string. Example: implode ['t';'h';'e'] => "the"
//
let implode (L:char list) = 
  new string(List.toArray L)

//
// Feel free to write your own functions here!
//cmd 1, length function.
let rec findLength L =
       match L with
       | [] -> 0
       | head::tail -> 1 + findLength tail

//cmd 2, number of vowels function.
let rec countVowels L =
       match L with
       | [] -> 0
       | head :: tail when head = 'a' || head = 'e' || head = 'i' || head = 'o' || head = 'u'
              -> 1 + countVowels tail
       | head :: tail -> countVowels tail


//original cmd 3, number of each vowel function. (now i use countEachChar)
let countEachVowel L =
       let subset = List.filter (fun x -> x = 'a' || x = 'e' || x = 'i' || x = 'o' || x = 'u') L
       let a = List.map(fun x -> if x = 'a' then 1 else 0) subset
       let e = List.map(fun x -> if x = 'e' then 1 else 0) subset
       let i = List.map(fun x -> if x = 'i' then 1 else 0) subset
       let o = List.map(fun x -> if x = 'o' then 1 else 0) subset
       let u = List.map(fun x -> if x = 'u' then 1 else 0) subset
       (List.sum a, List.sum e, List.sum i, List.sum o, List.sum u)


//cmd 3/4 number of each character functions.
let countEachChar x L =
       let subset = List.filter (fun e -> e = x) L
       findLength subset

let charList = ['a'; 'b'; 'c'; 'd'; 'e'; 'f'; 'g'; 'h'; 
'i'; 'j'; 'k'; 'l'; 'm'; 'n'; 'o'; 'p'; 'q'; 'r'; 's'; 
't'; 'u'; 'v'; 'w'; 'x'; 'y'; 'z'; '.'; '?'; '!'; ','; ';';
':'; '-'; '('; ')'; '['; ']'; '{'; '}';]

let letterList = ['a'; 'b'; 'c'; 'd'; 'e'; 'f'; 'g'; 'h'; 
'i'; 'j'; 'k'; 'l'; 'm'; 'n'; 'o'; 'p'; 'q'; 'r'; 's'; 
't'; 'u'; 'v'; 'w'; 'x'; 'y'; 'z';]

let rec printEachChar fullString charList =
       match charList with
       | [] -> ()
       | head :: tail -> 
              printfn "%A: %A" head (countEachChar head fullString) 
              printEachChar fullString tail

//cmd 5, check if phrase can be turned into a palindrome function.
let canBePalindrome L =
       let charCounts = List.map (fun c -> countEachChar c L) letterList
       let oddCounts = List.filter(fun count -> count % 2 = 1) charCounts
       (findLength oddCounts) <= 1


//cmd 6, rotate vowels function + helpers.
let rec findVowelIndex c L count =
       match L with
       | [] -> -1
       | head :: tail when head = c -> 
              count

       | head :: tail -> findVowelIndex c tail (count+1)

let rec rotateVowels L n =
       let vowels = ['a'; 'e'; 'i'; 'o'; 'u';]
       //let newList = []; //this list will be turned into a string later
       match L with
       | [] -> List.rev(n)
       | head :: tail when findVowelIndex head vowels 0 >= 0 ->
              let vowelIndex = findVowelIndex head vowels 0
              let newVowel = vowels.[(vowelIndex+1) % findLength vowels]
              rotateVowels tail (newVowel :: n)
       | head :: tail -> 
              rotateVowels tail (head :: n)
       
//cmd 7, all of the above function.
let allOfTheAbove L =
       printfn "Length of phrase: %A" (findLength L)
       printfn ""

       printfn "Number of vowels: %A" (countVowels L)
       printfn ""

       printfn "Number of each vowel in the phrase:"
       printfn "'a': %A" (countEachChar 'a' L)
       printfn "'e': %A" (countEachChar 'e' L)
       printfn "'i': %A" (countEachChar 'i' L)
       printfn "'o': %A" (countEachChar 'o' L)
       printfn "'u': %A" (countEachChar 'u' L)
       printfn ""

       printfn "Number of each character in the phrase:"
       printEachChar L charList
       printfn ""

       if canBePalindrome L then
                     printfn "The phrase can be rearranged into a palindrome!"
               else
                     printfn "The phrase cannot be rearranged into a palindrome."
       printfn ""

       printfn "Rotated vowels: %A" (implode (rotateVowels L []))
       printfn ""
//

[<EntryPoint>]
let main argv =
  printfn "Starting..."
  printfn ""

  // Read in the string from user input
  printf "Enter your input> "
  let input = System.Console.ReadLine()
  printfn ""

  // Turn the string into a list of characters
  let L = explode input
  printfn "Exploded: %A" L
  printfn ""

  // Print the options, and read in the selection from user input
  printfn "Select a command:"
  printfn "  1. Determine the length of the phrase"
  printfn "  2. Find the number of vowels in the phrase"
  printfn "  3. Calculate the number of each vowel in the phrase"
  printfn "  4. Calculate the number of each character in the phrase"
  printfn "  5. Check if the phrase can be rearranged into a palindrome"
  printfn "  6. Rotate the vowels in the phrase"
  printfn "  7. All of the above!"
  printf "Your choice> "
  let cmd = int(System.Console.ReadLine())
  printfn ""

  // Execute the selected command
  match cmd with
  | 1 -> // TO DO - length of phrase

       printfn "Length of phrase: %A" (findLength L)
       printfn ""
       ()
  | 2 -> // TO DO - number of vowels
       printfn "Number of vowels: %A" (countVowels L)
       printfn ""
       ()
  | 3 -> // TO DO - number of each vowel
       printfn "Number of each vowel in the phrase:"
       printfn "'a': %A" (countEachChar 'a' L)
       printfn "'e': %A" (countEachChar 'e' L)
       printfn "'i': %A" (countEachChar 'i' L)
       printfn "'o': %A" (countEachChar 'o' L)
       printfn "'u': %A" (countEachChar 'u' L)
       printfn ""
  | 4 -> // TO DO - number of each character
       printfn "Number of each character in the phrase:"
       printEachChar L charList
       printfn ""
  | 5 -> // TO DO - check if phrase can be turned into a palindrome
         if canBePalindrome L then
                     printfn "The phrase can be rearranged into a palindrome!"
               else
                     printfn "The phrase cannot be rearranged into a palindrome."
         printfn ""
  | 6 -> // TO DO - rotate vowels
         printfn "Rotated vowels: %A" (implode (rotateVowels L []))
         printfn ""
  | 7 -> // TO DO - all of the above
       allOfTheAbove L
  | _ -> printfn "Command not recognized."

  printfn "Done!"
  0  // return 0 => success, much like C++