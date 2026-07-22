let floyd_warshall g =
    let d_ijk = g in
    let n = Array.length g.(0) in
    (* Initialisation des distances *)
    for i=0 to n-1 do
        for j = 0 to n-1 do
            if d_ijk.(i).(j) = 0 then
                d_ijk.(i).(j) <- 9999 (* +inf *)
        done 
    done;
    (* Bottom up *)
    for k =1 to n-1 do
        for i = 0 to n-1 do
            for j =0 to n-1 do
                d_ijk.(i).(j) <- min (d_ijk.(i).(j)) (d_ijk.(i).(k)+d_ijk.(k).(j))
            done
        done
    done; d_ijk

