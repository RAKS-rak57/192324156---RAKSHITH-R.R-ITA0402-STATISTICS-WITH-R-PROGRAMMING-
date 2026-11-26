# 🎓 CampusPulse: Smart Campus Resource Optimization & SDG Analytics
## Official Capstone Project Presentation Slide Deck (PPT Ready)

---

## 📌 Slide 1: Title & Executive Overview
- **Project Title:** CampusPulse — Analysis and Visualization of Waiting Time, Classroom Occupancy, and Lab Utilization Using R
- **Target UN SDGs:** SDG-4 (Quality Education), SDG-9 (Industry, Innovation & Infrastructure), SDG-12 (Responsible Consumption & Production)
- **Domain:** Smart Campus Operations, Queuing Theory, Spatial Utilization, and Green Cloud Computing
- **Core Platform:** R 4.6.1, R Shiny Framework, Plotly Interactive 3D Graphics, Custom Glassmorphic UI/UX
- **Presenters / Authors:** Capstone Engineering Team

---

## 🏛️ Slide 2: End-to-End System Architecture
*Embed Image:* `campuspulse_architecture_diagram_1795062929331.jpg`

- **Role-Based Authentication Gateway:** Granular personas for Students, Faculty Members, and Lab In-Charges with scoped privileges.
- **Dynamic Learning Resource Catalog:** Real-time hardware vs. software feature filtering, charger port telemetry, Wi-Fi 6 bandwidth rates, and in-charge contacts.
- **Interactive Reservation & Auto-Expiry Engine:** Active session countdown timers, automated release back to `AVAILABLE` status, and zero orphaned space allocation.
- **Multi-Module Analytics Core:** Synchronized pipeline linking service delays, lecture hall attendance, workstation idle states, and SLA compliance metrics.
- **SDG Sustainability Translation:** Automated carbon footprint and financial waste engine translating physical vacancy into electrical losses ($85\,\text{W}$ PC standby, $1.8\,\text{kW}$ HVAC).

---

## ⏱️ Slide 3: Module 1 — Student Service Waiting-Time Analysis
*Tech Stack Graphic:* `campuspulse_module1_tech_stack_slide_v3_1795063574280.jpg`

### 5 Crisp Highlights for Presentation:
1. **End-to-End Queue Lifecycle Tracking:** Captures anonymized Student ID, Arrival Time, Service Start Time, Service End Time, Counter ID, and Service Type to measure true delay points.
2. **Key Operational Benchmarks (Mean & Median KPIs):** Pinpoints peak congestion windows (10:00–12:00 & 14:00–16:00), separates normal distributions from long-tail service anomalies, and computes counter-wise service duration.
3. **Live Operational Counter Status & Reason Flags:** Surfaces real-time operational states across service desks; when a desk is unavailable, dynamic flags identify the root cause (System Maintenance, Staff Break, Offline).
4. **Interactive Priority Ticketing & SLA Escalation:** Allows students to mark urgent inquiries with an "Urgent Request Flag", notifying staff and reordering service queues to maintain strict $< 10\text{ min}$ SLAs.
5. **3D Interactive Bubbly Scatter Dynamics:** Employs R `plotly` 3D space (`Wait Time` vs. `Service Duration` vs. `Queue Arrival`) with bubble volumes scaled to queue density for immediate bottleneck identification.

---

## 🏫 Slide 4: Module 2 — Classroom Occupancy & Spatial Balancing
*Tech Stack Graphic:* `module2_tech_stack_infographic_1795063533988.jpg`

### 5 Crisp Highlights for Presentation:
1. **Real-Time Attendance vs. Capacity Ratio:** Computes dynamic room occupancy percentages ($\text{Occupancy Rate} = \frac{\text{Actual Attendance}}{\text{Room Capacity}} \times 100\%$) across standard classrooms, seminar halls, and smart amphitheaters.
2. **Threshold-Driven Space Classification:** Categorizes facilities instantaneously into 4 distinct operational states: Overcrowded ($>95\%$), Optimal Utilization ($60\% - 95\%$), Underutilized ($<40\%$), and Vacant.
3. **Hardware vs. Software Spec Discovery:** Equips faculty and students with instant filtering for Arduino/IoT kits vs. Software setups equipped with Wi-Fi 6 (600 Mbps), dual-boot OS, and power outlets.
4. **Dynamic Space Rebalancing Algorithm:** Flags underutilized lecture halls and automatically recommends re-routing crowded sections into vacant spaces to eliminate overcrowding without building new infrastructure.
5. **3D Spatial Geometry Scatter Visualization:** Maps `Enrolled Capacity` vs. `Actual Attendance` vs. `Utilization %` with color-coded safety markers and direct room in-charge telemetry.

---

## 💻 Slide 5: Module 3 — Computer Laboratory Utilization & Energy Audit
*Tech Stack Graphic:* `campuspulse_module3_tech_stack_1795063548086.jpg`

### 5 Crisp Highlights for Presentation:
1. **Granular Fleet Workstation Telemetry:** Audits total available computers versus active machines in real-time across AI/Deep Learning, Cloud Computing, IoT, and Cyber Labs.
2. **Peak Contention Matrix & 2D Heatmaps:** Identifies heavy lab contention hours across weekly schedules, isolating underutilized off-peak hours (morning 08:00–10:00 and evening 16:00–18:00).
3. **3D Workload Topography Surface Mesh:** Visualizes workstation utilization as a continuous 3D mathematical mesh landscape, making lab congestion gradients instantly visible.
4. **UN SDG-12 Quantified Energy & Carbon Waste:** Converts idle machines ($85\,\text{W}$ PC standby) and vacant climate control ($1.8\,\text{kW}$ HVAC) into wasted $\text{kWh}$, $\text{kg CO}_2$ footprint, and financial loss in Indian Rupees ($\text{INR}$).
5. **Smart Laboratory Booking with Auto-Expiry:** Enables faculty and student groups to reserve lab slots with time bounds, triggering real-time countdowns and automatic resource recycling upon session completion.

---

## 🛠️ Slide 6: Technology Stack & Architectural Ecosystem
*Embed Image:* `campuspulse_tech_stack_infographic_1795062958992.jpg`

| Component Layer | Technology / Package | Functional Role in CampusPulse |
| :--- | :--- | :--- |
| **Core Runtime & Server** | `R 4.6.1` + `RStudio` | High-performance statistical computing and backend data manipulation |
| **Reactive Web Framework** | `shiny` | Reactive graph state management, dynamic UI rendering, and session dispatch |
| **Data Engineering** | `dplyr`, `tidyr`, `readr` | Vectorized wrangling, grouping, threshold classifications, and real-time joins |
| **Temporal Math Engine** | `lubridate` | High-precision timestamp arithmetic, time-period countdowns, and duration deltas |
| **Interactive 2D/3D Graphics** | `plotly` | WebGL-accelerated 3D bubbly scatter plots, interactive heatmaps, and mesh surfaces |
| **Modern Frontend & Design** | `HTML5`, `CSS3`, `JavaScript` | Custom Puffin-inspired Navy & White glassmorphic cards, shining light-sweep buttons, and toasts |
| **Environmental Math Engine**| SDG Mathematical Formulas | Real-time carbon emission factors ($0.82\,\text{kg CO}_2/\text{kWh}$), energy loss & tree offset modeling |

---

## 🌍 Slide 7: Sustainable Development Goals (SDGs) Realized
- **SDG 4 (Quality Education):** Equalized access to academic facilities, eliminating overcrowded learning conditions and ensuring students locate hardware/software resources immediately.
- **SDG 9 (Industry, Innovation & Infrastructure):** Modernized legacy campus infrastructure into a predictive, smart, sensor-ready operational ecosystem.
- **SDG 12 (Responsible Consumption & Production):** Eradicated ghost lab electricity waste, providing campus administrators with actionable telemetry to shut down idle systems.
