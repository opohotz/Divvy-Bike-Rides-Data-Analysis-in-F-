(*
    PROGRAM: Displays statistics of data representing Divvy bikes.
    DATE: Aprl 9th, 2025
    STUDENT:Anjali Viswan
    NETID: avisw2
    UIN: 672873636
    PROFESSOR: Ellen Kidane
    CLASS: CS 341
    CREDIT TO: UIC Computer Science Department
    LANGUAGE: F#
*)
module Program
open System
open System.IO
// --------------------------------------------------------------
// 
// ParseLine and ParseInput
//
// Given a sequence of strings representing Divvy data, 
// parses the strings and returns a list of lists. Each
// sub-list denotes one bike ride.
// 
// Example:
//   [ [21864678; 6035; 3000; 23; 317; 338; 1; 1; 1974]; ... ]
//
// The values are:
//    trip_id
//    bike_id
//    trip_duration   (seconds)
//    starting_hour   (between 0 and 23)
//    from_station_id
//    to_station_id
//    is_subscriber   (1 if yes, 0 if no)
//    gender          (0 if not specified, 1 if identifies as male, 2 if identifies as female)
//    birth_year      (0 if not specified)
// 

// USAGE: Trip Count & Parsing
// - takes a string list list and splices string on a comma, returns sequence in string list list

// --------------------------------------------------------------
// defined functions outside of main
// 
let ParseInput (lines: seq<string>) : string list list = // Creates the list of lists spliced by the comma.
    lines
    |> Seq.map (fun line -> line.Split(',') |> List.ofSeq)
    |> List.ofSeq

// USAGE: Gender count
// takes the string list list and a specified sec (1-Male, 2-Female, 0-Not Recorded)
let countGender (rideList: string list list) (sex: string) =
    rideList
    |> List.fold (fun total ride -> 
        if ride.[7] = sex then total + 1 else total) 0

// USAGE: Average Age Statistic
// Takes the string list list, checks last element for year, supstracts from current year to get age. Returns sum.
let sumAges (rideList: string list list)  =
    rideList
    |> List.fold (fun total ride -> if (int ride.[8]) = 0 then total else total + (System.DateTime.Now.Year - int ride.[8]) ) 0 

// USAGE: Average Age Count, ignoring non-recorded ages.
// Takes the string list list, Counts the birth years avoiding '0' birth years, aka non-recorded element. Returns total recorded ages.
let countSpecifiedBirthYears (rideList: string list list) =
    rideList
    |> List.fold (fun total ride -> if (int ride.[8]) <> 0 then total + 1 else total) 0

// USAGE: Ride Duration count
// Takes the ride list, a lower bound and upper bound, and counts total ride durations within these bounds
// lower < duration <= upper
let countDuration (rideList: string list list) lowerB upperB =
    rideList
    |> List.fold (fun total ride -> 
        let duration = float ride.[2] / 60.0 // Convert seconds to minutes
        if duration > lowerB && duration <= upperB  then 
            total + 1.0 
        else 
            total) 0.0

//USAGE: Histogram
// Takes the ride list, and the specified hour, counts how many start times are in the specific hour.
let totalStartTimes (rideList: string list list) (hour) =
    rideList
    |> List.fold (fun total ride -> 
        if ride.[3] = hour then total + 1 else total) 0

//USAGE: Histogram
//Formats Histogram with *. Takes an int, prints that many stars.
let printStars n =
    let stars = String.replicate n "*"
    stars

// --------------------------------------------------------------
// main function
// 

[<EntryPoint>]
let main argv =
  printfn "Project 3: Divvy Rides Data Analysis with F#"
  printfn "CS 341, Spring 2025"
  printfn ""
  printfn "This application allows you to analyze and visualize"
  printfn "information about Divvy bike rides in Chicago, such as"
  printfn "the number of male/female riders, the average age, etc."
  printfn ""

  printf "Enter the name of the file with the Divvy ride data: "
  System.Console.Out.Flush() // just incase
  // ATTEMPT TO OPEN FILE :)
  let filename = System.Console.ReadLine() // user gives filename
  let contents = System.IO.File.ReadLines(filename) // read contents
  let ridedata = ParseInput contents // parse contents
 
  //TRIPS ---  :)
  let numTrips = List.length ridedata //counts lines in data for total number of trips.
  printfn ""
  printfn "Number of Trips: %A" numTrips
  printfn ""

  //GENDER OF RIDERS --- :)
  let men, men_P, women, women_P = //men_P and woman_P are percents respectively, men women are totals.
    if List.length ridedata = 0 then
        // Assign zero values when ridedata is empty
        0, 0.0, 0, 0.0
    else
        // Otherwise, compute counts and ratios
        let men = countGender ridedata "1" // men = 1
        let men_P = 100.0*(float men / float (List.length ridedata)) // male %
        let women = countGender ridedata "2" // women = 2
        let women_P = 100.0*(float women / float (List.length ridedata)) // women %
        men, men_P, women, women_P //thrown back data

  printfn "Number of Riders Identifying as Male: %A (%A%%)" men men_P
  printfn "Number of Riders Identifying as Female: %A (%A%%)" women women_P
  printfn ""

  //RIDER AGES --- :)
  let specifiedBirthYearCount = countSpecifiedBirthYears ridedata // Filters non-essential dates.
  let avgAge: float = 
    if specifiedBirthYearCount > 0 //avoid empty cases
        then float (sumAges ridedata) / float specifiedBirthYearCount //calculate average
        else 0.0 //default value
  printfn "Average Age: %A" avgAge
  printfn ""
  
  //DURATIONS ---  :)
  let thirty = countDuration ridedata 0 30 ///0-30 mins
  let sixty = countDuration ridedata 30 60//30-60 mins
  let oneTwenty = countDuration ridedata 60 120//60-120 mins
  let longAssRide = countDuration ridedata 120 1440 // 2 Hours

  let total = float thirty + sixty + oneTwenty + longAssRide //sum of durations
  printfn "Ride Durations: "
  if total = 0 then //default empty case print
    printfn "   0-30 mins: 0 (0.0%%)" 
    printfn "   30-60 mins: 0 (0.0%%)" 
    printfn "   60-120 mins: 0 (0.0%%)" 
    printfn "   > 2 hours: 0 (0.0%%)" 
  else //some value exists, print statistics of total and percent coverage.
    printfn "   0-30 mins: %A (%A%%)"  (int thirty) (100.0*(float thirty/float total) )
    printfn "   30-60 mins: %A (%A%%)" (int sixty) (100.0*(float sixty/float total) )
    printfn "   60-120 mins: %A (%A%%)" (int oneTwenty) (100.0*(float oneTwenty/float total) )
    printfn "   > 2 hours: %A (%A%%)" (int longAssRide) (100.0*(float longAssRide/float total) )
    printfn ""

  //HISTOGRAM --- :)
  // For each hour 0-23, prints totals/100 100, and the total count
  printfn "Histogram of Start Times:"
  printfn "   0: %s%A"  (printStars ((totalStartTimes ridedata "0")/100)) (totalStartTimes ridedata "0")
  printfn "   1: %s%A"  (printStars ((totalStartTimes ridedata "1")/100)) (totalStartTimes ridedata "1")
  printfn "   2: %s%A"  (printStars ((totalStartTimes ridedata "2")/100)) (totalStartTimes ridedata "2")
  printfn "   3: %s%A"  (printStars ((totalStartTimes ridedata "3")/100)) (totalStartTimes ridedata "3")
  printfn "   4: %s%A"  (printStars ((totalStartTimes ridedata "4")/100)) (totalStartTimes ridedata "4")
  printfn "   5: %s%A"  (printStars ((totalStartTimes ridedata "5")/100)) (totalStartTimes ridedata "5")
  printfn "   6: %s%A"  (printStars ((totalStartTimes ridedata "6")/100)) (totalStartTimes ridedata "6")
  printfn "   7: %s%A"  (printStars ((totalStartTimes ridedata "7")/100)) (totalStartTimes ridedata "7")
  printfn "   8: %s%A"  (printStars ((totalStartTimes ridedata "8")/100)) (totalStartTimes ridedata "8")
  printfn "   9: %s%A"  (printStars ((totalStartTimes ridedata "9")/100)) (totalStartTimes ridedata "9")
  printfn "  10: %s%A"  (printStars ((totalStartTimes ridedata "10")/100)) (totalStartTimes ridedata "10")
  printfn "  11: %s%A"  (printStars ((totalStartTimes ridedata "11")/100)) (totalStartTimes ridedata "11")
  printfn "  12: %s%A"  (printStars ((totalStartTimes ridedata "12")/100)) (totalStartTimes ridedata "12")
  printfn "  13: %s%A"  (printStars ((totalStartTimes ridedata "13")/100)) (totalStartTimes ridedata "13")
  printfn "  14: %s%A"  (printStars ((totalStartTimes ridedata "14")/100)) (totalStartTimes ridedata "14")
  printfn "  15: %s%A"  (printStars ((totalStartTimes ridedata "15")/100)) (totalStartTimes ridedata "15")
  printfn "  16: %s%A"  (printStars ((totalStartTimes ridedata "16")/100)) (totalStartTimes ridedata "16")
  printfn "  17: %s%A"  (printStars ((totalStartTimes ridedata "17")/100)) (totalStartTimes ridedata "17")
  printfn "  18: %s%A"  (printStars ((totalStartTimes ridedata "18")/100)) (totalStartTimes ridedata "18")
  printfn "  19: %s%A"  (printStars ((totalStartTimes ridedata "19")/100)) (totalStartTimes ridedata "19")
  printfn "  20: %s%A"  (printStars ((totalStartTimes ridedata "20")/100)) (totalStartTimes ridedata "20")
  printfn "  21: %s%A"  (printStars ((totalStartTimes ridedata "21")/100)) (totalStartTimes ridedata "21")
  printfn "  22: %s%A"  (printStars ((totalStartTimes ridedata "22")/100)) (totalStartTimes ridedata "22")
  printfn "  23: %s%A"  (printStars ((totalStartTimes ridedata "23")/100)) (totalStartTimes ridedata "23")

  printfn ""
  printfn "Exiting program."
  0
  // EL FIN