module GenericMetadata

let inline IsHashtagChar(c) = System.Char.IsLetterOrDigit(c)

let AllHashtags(s:string) =
    if s=null then 
        []
    else
        let mutable keys = []
        let mutable i = 0
        while i < s.Length-1 do
            if s.Chars(i)='#' then
                let mutable j = i+1
                while j < s.Length && IsHashtagChar(s.Chars(j)) do
                    j <- j + 1
                if j>i+1 then
                    let key = s.Substring(i+1, j-i-1)
                    i <- j
                    let extra = 
                        if j < s.Length && s.Chars(j)='[' then
                            let mutable k = j+1
                            while k < s.Length && s.Chars(k) <> ']' do
                                k <- k + 1
                            if k < s.Length && s.Chars(k) = ']' && k>j+1 then
                                let firstBracketContents = s.Substring(j+1,k-j-1)
                                i <- k
                                firstBracketContents
                            else
                                null
                        else
                            null
                    keys <- (key,extra) :: keys
                else
                    i <- i + 1
            else
                i <- i + 1
        keys

type Location(zone,x,y) =
    do
        if zone > 99 || x > 99 || y > 99 || zone < 0 || x < 0 || y < 0 then
            failwith "bad Location data"
    member this.Zone = zone
    member this.X = x
    member this.Y = y
    override this.GetHashCode() = zone*10000 + x*100 + y
    override this.Equals(o) =
        match o with
        | :? Location as l -> l.Zone = this.Zone && l.X = this.X && l.Y = this.Y
        | _ -> false

type Extra = {      // record, so as to have value equality/comparison semantics
    TextOverride : string       // null means no override
    }
let ExtraEmpty = { TextOverride = null }

type MetadataStore() =
    let emptyDict = System.Collections.Generic.Dictionary<_,_>()
    let data = System.Collections.Generic.Dictionary<string,System.Collections.Generic.Dictionary<Location,Extra[]> >()
    member this.ChangeNote(loc, oldNote, newNote) =
        let oldKeys = AllHashtags(oldNote)
        let newKeys = AllHashtags(newNote)
        for k,_ in oldKeys do
            match data.TryGetValue(k) with
            | false, _ -> ()
            | true, d -> d.Remove(loc) |> ignore
        for k,extra in newKeys do
            match data.TryGetValue(k) with
            | false, _ -> 
                let d = System.Collections.Generic.Dictionary<_,_>()
                d.Add(loc, [|{TextOverride=extra}|])
                data.Add(k, d)
            | true, d -> 
                match d.TryGetValue(loc) with
                | false, _ -> d.Add(loc, [|{TextOverride=extra}|])
                | true, prior -> d.[loc] <- [|yield! prior; yield {TextOverride=extra}|]
    member this.LocationsForKey(k) =
        match data.TryGetValue(k) with
        | false, _ -> System.Collections.Generic.HashSet()
        | true, d -> System.Collections.Generic.HashSet(d.Keys)
    member this.DictionariesForKey(k) =
        match data.TryGetValue(k) with
        | false, _ -> emptyDict
        | true, d -> d
    member this.AllKeys() = [| for z in data.Keys do if data.[z].Count > 0 then yield z |]

////////////////////////////////////////////////////////
// linkages
//
// (30,40) in text means links to 30,40 in this zone
// (zone02) in text means links to same coords but zone02
// (zone02,30,40) in text means links to that location

let compiled = System.Text.RegularExpressions.RegexOptions.Compiled
let coordsRegex = new System.Text.RegularExpressions.Regex("\((\d\d),(\d\d)\)", compiled)               // x,y
let fullRegex = new System.Text.RegularExpressions.Regex("\(zone(\d\d),(\d\d),(\d\d)\)", compiled)      // z,x,y
let altFullRegex = new System.Text.RegularExpressions.Regex("\((\d\d),(\d\d),zone(\d\d)\)", compiled)   // x,y,z
let zoneRegex = new System.Text.RegularExpressions.Regex("\(zone(\d\d)\)", compiled)                    // z

let FindAllLinkages(note:string, curZone, curX, curY) =
    let locs = ResizeArray()
    if note <> null then
        for m in coordsRegex.Matches(note) do
            let x,y = int m.Groups.[1].Value, int m.Groups.[2].Value
            locs.Add(new Location(curZone, x, y), m.Groups.[0].Value)
        for m in fullRegex.Matches(note) do
            let z,x,y = int m.Groups.[1].Value, int m.Groups.[2].Value, int m.Groups.[3].Value
            locs.Add(new Location(z, x, y), m.Groups.[0].Value)
        for m in altFullRegex.Matches(note) do
            let x,y,z = int m.Groups.[1].Value, int m.Groups.[2].Value, int m.Groups.[3].Value
            locs.Add(new Location(z, x, y), m.Groups.[0].Value)
        for m in zoneRegex.Matches(note) do
            let z = int m.Groups.[1].Value
            locs.Add(new Location(z, curX, curY), m.Groups.[0].Value)
    locs

            