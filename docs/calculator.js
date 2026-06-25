const coefs = {
  "(Intercept)": 0.022920778,
  "costs_k": -0.041436186,
  "qalys": 1.258235541,
  "oncologyOncology": 0.177214649,
  "evidenceitc": -2.044174959,
  "patients": 0.006307243,
  "attemptreassessment": -1.600238188
};

function predictProbability(input) {
  let eta = coefs["(Intercept)"];

  eta += coefs["costs_k"] * input.costs_k;
  eta += coefs["qalys"] * input.qalys;
  eta += coefs["patients"] * input.patients;

  if (input.oncology === "Oncology") {
    eta += coefs["oncologyOncology"] || 0;
  }
  if (input.evidence === "itc") {
    eta += coefs["evidenceitc"] || 0;
  }
  if (input.attempt === "reassessment") {
    eta += coefs["attemptreassessment"] || 0;
  }

  return 1 / (1 + Math.exp(-eta));
}

function handleSubmit() {
  const input = {
    costs_k:  parseFloat(document.getElementById("costs_k").value) / 10000,
    qalys:    parseFloat(document.getElementById("qalys").value),
    patients: parseFloat(document.getElementById("patients").value),
    oncology: document.getElementById("oncology").value,
    evidence: document.getElementById("evidence").value,
    attempt:  document.getElementById("attempt").value
  };

  const p = predictProbability(input);
  const pct = p * 100;

  const resultBlock = document.getElementById("result-block");
  const resultNumber = document.getElementById("result-number");
  const resultTag = document.getElementById("result-tag");
  const barFill = document.getElementById("bar-fill");

  resultBlock.classList.add("visible");
  resultNumber.textContent = pct.toFixed(1) + "%";
  barFill.style.width = Math.min(Math.max(pct, 0), 100) + "%";

  if (p >= 0.5) {
    resultTag.textContent = "Likely recommended";
    resultTag.className = "result-tag pos";
  } else {
    resultTag.textContent = "Likely not recommended";
    resultTag.className = "result-tag neg";
  }
}

document.addEventListener("DOMContentLoaded", () => {
  document.getElementById("predict-btn").addEventListener("click", handleSubmit);
});