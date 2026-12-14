// Compare every mapped value against an independent base R reference.
// This fixture includes ties and a nonmonotone additive target.
use multiverse_analysis::{QuantileMapParams, quantile_map_once};
use polars::prelude::*;
use std::process::Command;

#[test]
fn projected_quantiles_agree_with_r() {
    if which::which("Rscript").is_err() {
        eprintln!("Rscript unavailable");
        return;
    }
    let rt = vec![
        350., 350., 400., 550., 460., 520., 525., 540., 550., 600., 610., 680., 405., 500., 800.,
        900.,
    ];
    let input = df!("rt"=>&rt, "participant_id"=>vec!["p";16],
        "cong"=>["-1","1"].repeat(8), "prev_cong"=>["-1","-1","1","1"].repeat(4))
    .unwrap();
    let result = quantile_map_once(
        input,
        QuantileMapParams {
            scale_col: "rt".into(),
            kappa: 5.,
            ngrid: 200,
        },
    )
    .unwrap();
    let code = r#"
    rt <- as.numeric(commandArgs(TRUE))
    a <- rep(c(-1,1),8)
    b <- rep(c(-1,-1,1,1),4)
    p <- seq(0,1,length.out=200)
    q <- function(x) quantile(x,p,type=8,names=FALSE)
    projected <- sapply(seq_along(rt), function(i) {
        cell <- rt[a==a[i] & b==b[i]]
        u <- mean(cell <= rt[i])
        grid <- q(rt[a==a[i]]) + q(rt[b==b[i]]) - q(rt)
        approx(p,isoreg(grid)$yf,u)$y
    })
    cat(sprintf("%.12f",projected))
    "#;
    let r = Command::new("Rscript")
        .args(["--vanilla", "-e", code])
        .args(rt.iter().map(f64::to_string))
        .output()
        .unwrap();
    assert!(r.status.success(), "{}", String::from_utf8_lossy(&r.stderr));
    let reference: Vec<f64> = String::from_utf8(r.stdout)
        .unwrap()
        .split_whitespace()
        .map(|x| x.parse().unwrap())
        .collect();
    assert_eq!(reference.len(), rt.len());
    for (a, b) in result
        .column("rt")
        .unwrap()
        .f64()
        .unwrap()
        .into_no_null_iter()
        .zip(reference)
    {
        assert!((a - b).abs() < 1e-8, "{a} != {b}");
    }
}
