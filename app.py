# =================== IMPORT ===================
import streamlit as st
import pandas as pd
import plotly.express as px
import geopandas as gpd
import folium
from streamlit_folium import st_folium
from streamlit_option_menu import option_menu
import matplotlib.pyplot as plt
import seaborn as sns
from st_aggrid import AgGrid, GridOptionsBuilder, JsCode
import branca.colormap



# =================== STYLE ===================
st.set_page_config(page_title="TBC Dashboard Jawa Barat", layout="wide")

st.markdown("""
    <style>
    /* Background dan layout umum */
    body {
        background-color: #f8f9fa;
    }
    /* Sidebar style */
    [data-testid="stSidebar"] {
        background-color: #932f60 !important;
    }
    [data-testid="stSidebar"] * {
        color: white !important;
        font-weight: bold !important;
    }
    /* Warna judul */
    h1, h2, h3, h4 {
        color: #932f60 !important;
        font-weight: bold !important;
    }
    /* Tampilan card */
    .block-container {
        background-color: white;
        border-radius: 15px;
        padding: 20px;
        box-shadow: 0px 4px 12px rgba(0, 0, 0, 0.1);
    }
    /* Table dan plot */
    .stDataFrame, .stPlotlyChart, .stMarkdown {
        background-color: white !important;
        border-radius: 15px !important;
        padding: 15px !important;
        box-shadow: 0px 4px 8px rgba(0,0,0,0.05);
    }
    </style>
""", unsafe_allow_html=True)

# =================== DATA ===================
data = pd.read_csv("DataTBC.csv")

data.columns = [
    "Wilayah", "Populasi", "Rumah_Layak_Pct",
    "Miskin_Pct", "Kasus_TBC", "Kepadatan"
]

# Tambah kolom turunan biar sesuai Shiny
data["Tipe"] = data["Wilayah"].apply(lambda x: "Kota" if "KOTA" in x.upper() else "Kabupaten")
data["Prevalensi"] = (data["Kasus_TBC"] / data["Populasi"]) * 100000

# =================== SIDEBAR ===================
with st.sidebar:
    selected = option_menu(
        menu_title=None,  # <-- biar ga muncul judul sama sekali
        options=["Home","Data", "Statistika", "Epidemiologi", "Analisis", "Peta", "Interpretasi"],
        icons=['table', 'bar-chart', 'clipboard-data', 'graph-up', 'map', 'card-text'],
        menu_icon="activity",
        default_index=0,
        styles={
            "container": {"padding": "5!important", "background-color": "#932f60"},
            "icon": {"color": "white", "font-size": "20px"},
            "nav-link": {"color": "white", "font-size": "16px", "text-align": "left"},
            "nav-link-selected": {"background-color": "#ed8eb8"}
        }
    )

# =================== TAB HOME ===================
if selected == "Home":
    st.title("🏠 Dashboard Kasus TBC Jawa Barat 2024")

    col1, col2 = st.columns(2)

    # === PROFIL PENELITI ===
    with col1:
        st.markdown(
            """
<div style='background: #E8F4F8; padding: 20px; border-radius: 10px; 
            box-shadow: 0px 2px 5px rgba(0,0,0,0.1); margin-bottom: 20px;'>
  <h3 style='color: #0D1B2A; font-weight: bold; display: flex; align-items: center;'>
    <span style="font-size: 25px; margin-right: 10px;">👩‍🎓</span> Profil Peneliti
  </h3>
  <hr style='border: 1px solid #0D1B2A; margin-top: 10px; margin-bottom: 15px;'>
  <p style='line-height: 1.8;'>
    <strong>Nama:</strong> Reira Falisha Adrevi<br>
    <strong>NPM:</strong> 140610230002<br>
    <em>Mahasiswa Statistika, Universitas Padjadjaran</em>
  </p>
  <hr style='border: 0.5px solid #0D1B2A;'>
  <p style='line-height: 1.8;'>
    <strong>Nama:</strong> Shahnaz Putri Dendawijaya<br>
    <strong>NPM:</strong> 140610230017<br>
    <em>Mahasiswa Statistika, Universitas Padjadjaran</em>
  </p>
  <hr style='border: 0.5px solid #0D1B2A;'>
  <p style='line-height: 1.8;'>
    <strong>Nama:</strong> Mona Yola Lumban Raja<br>
    <strong>NPM:</strong> 140610230081<br>
    <em>Mahasiswa Statistika, Universitas Padjadjaran</em>
  </p>
</div>
            """,
            unsafe_allow_html=True
        )

    # === OVERVIEW DASHBOARD ===
    with col2:
        st.markdown(
            """
<div style='background: #FFE8E8; padding: 20px; border-radius: 10px; 
            box-shadow: 0px 2px 5px rgba(0,0,0,0.1); margin-bottom: 20px;'>
  <h3 style='color: #C62828; font-weight: bold; display: flex; align-items: center;'>
    <span style="font-size: 25px; margin-right: 10px;">📊</span> Overview Dashboard
  </h3>
  <hr style='border: 1px solid #C62828; margin-top: 10px; margin-bottom: 15px;'>
  
  <p style='line-height: 1.8;'>
    <b>Hal yang dapat ditemukan dalam dashboard:</b>
  </p>
  <ul style='line-height: 1.8;'>
      <li>Hasil perhitungan kejadian TBC dari sisi epidemiologis</li>
      <li>Visualisasi data penelitian terhadap kasus TBC</li>
  </ul>

  <p style='line-height: 1.8; margin-top: 15px;'>
      <b>Data yang digunakan dalam analisis ini meliputi:</b>
  </p>

  <ul style='line-height: 1.8;'>
    <li>Jumlah kasus TBC di Jawa Barat tahun 2024</li>
    <li>Jumlah penduduk</li>
    <li>Persentase penduduk miskin</li>
    <li>Kepadatan penduduk</li>
    <li>Jumlah rumah layak huni</li>
  </ul>
</div>
            """,
            unsafe_allow_html=True
        )

# =================== TAB 1: DATA ===================
from st_aggrid import AgGrid, GridOptionsBuilder

# =================== TAB 1: DATA ===================
if selected == "Data":
    st.title("📊 Data Kasus TBC dan Faktor Pendukung di Provinsi Jawa Barat Tahun 2024")

    # Buat konfigurasi tabel
    gb = GridOptionsBuilder.from_dataframe(data)
    gb.configure_pagination(paginationAutoPageSize=False, paginationPageSize=10)  # 10 baris per halaman
    gb.configure_default_column(
        editable=False, sortable=True, filter=True, resizable=True
    )
    gb.configure_grid_options(domLayout='normal', quickFilter=True)
    gb.configure_grid_options(enableQuickFilter=True)
    grid_options = gb.build()

    # Tambahkan kotak pencarian di atas tabel (manual)
    search = st.text_input("🔍 Cari data di tabel:", "")

    if search:
        df_filtered = data[data.apply(lambda row: row.astype(str).str.contains(search, case=False).any(), axis=1)]
    else:
        df_filtered = data

    # Render tabel
    AgGrid(
        df_filtered,
        gridOptions=grid_options,
        theme="material",
        fit_columns_on_grid_load=True,
        enable_enterprise_modules=False,
        height=400,
    )

    st.markdown("</div>", unsafe_allow_html=True)


# =================== TAB 2: STATISTIKA ===================
elif selected == "Statistika":
    with st.container():
        st.title("📈 Statistik Deskriptif")

        desc_var = st.selectbox(
            "Pilih Variabel",
            ["Kasus_TBC", "Populasi", "Miskin_Pct", "Kepadatan", "Rumah_Layak_Pct"]
        )
        plot_type = st.radio("Tipe Plot", ["Histogram", "Boxplot"], horizontal=True)

        col1, col2 = st.columns(2)

        with col1:
            if plot_type == "Histogram":
                fig = px.histogram(
                    data, x=desc_var, nbins=15, marginal="box",
                    color_discrete_sequence=["#932f60"]
                )
                st.plotly_chart(fig, use_container_width=True)
            else:
                fig = px.box(data, y=desc_var, points="all", color_discrete_sequence=["#932f60"])
                st.plotly_chart(fig, use_container_width=True)

        with col2:
            st.subheader("Ringkasan Statistik")
            desc = data[desc_var].describe().reset_index()
            st.dataframe(desc, use_container_width=True)

# =================== TAB 3: EPIDEMIOLOGI ===================
elif selected == "Epidemiologi":
    st.title("📋 Ukuran Epidemiologi TBC Jawa Barat 2024")

    # ================== RINGKASAN ==================
    st.markdown("""
    <div style='background-color:white; padding:20px; border-radius:12px; 
                box-shadow:0 4px 10px rgba(0,0,0,0.1); margin-bottom:25px;'>
    <h4 style='color:#932f60; font-weight:bold;'>Ringkasan Statistik Epidemiologi</h4>
    """, unsafe_allow_html=True)

    # Buat kolom tambahan Attack Rate
    data["Attack_Rate"] = (data["Kasus_TBC"] / data["Populasi"]) * 100

    summary_data = pd.DataFrame({
        "Indikator": [
            "Total Populasi Jawa Barat",
            "Total Kasus TBC",
            "Crude Prevalence Rate (per 100.000)",
            "Attack Rate Rata-rata (%)",
            "Wilayah Prevalensi Tertinggi",
            "Nilai Prevalensi Tertinggi (per 100.000)",
            "Wilayah Prevalensi Terendah",
            "Nilai Prevalensi Terendah (per 100.000)",
            "Standar Deviasi Prevalensi",
            "Koefisien Variasi (%)"
        ],
        "Nilai": [
            f"{int(data['Populasi'].sum()):,}".replace(",", "."),
            f"{int(data['Kasus_TBC'].sum()):,}".replace(",", "."),
            round((data['Kasus_TBC'].sum() / data['Populasi'].sum()) * 100000, 2),
            round(data["Attack_Rate"].mean(), 2),
            data.loc[data["Prevalensi"].idxmax(), "Wilayah"],
            round(data["Prevalensi"].max(), 2),
            data.loc[data["Prevalensi"].idxmin(), "Wilayah"],
            round(data["Prevalensi"].min(), 2),
            round(data["Prevalensi"].std(), 2),
            round((data["Prevalensi"].std() / data["Prevalensi"].mean()) * 100, 2)
        ]
    })

    # Styling tabel ringkasan
    gb = GridOptionsBuilder.from_dataframe(summary_data)
    gb.configure_default_column(editable=False, wrapText=True, autoHeight=True)
    gb.configure_grid_options(domLayout='autoHeight')
    grid_options = gb.build()

    AgGrid(
    summary_data,
    gridOptions=grid_options,
    fit_columns_on_grid_load=True,
    theme="material",
    height=400,
    allow_unsafe_jscode=True
)


    st.markdown("</div>", unsafe_allow_html=True)

    # ================== DETAIL PER WILAYAH ==================
    st.markdown("""
    <div style='background-color:white; padding:20px; border-radius:12px; 
                box-shadow:0 4px 10px rgba(0,0,0,0.1);'>
    <h4 style='color:#932f60; font-weight:bold;'>Detail Lengkap per Wilayah (27 Kabupaten/Kota)</h4>
    """, unsafe_allow_html=True)

    # Siapkan tabel detail
    detail = data.copy()
    detail["Attack_Rate"] = (detail["Kasus_TBC"] / detail["Populasi"]) * 100
    detail["Prevalensi"] = detail["Prevalensi"].round(2)
    detail["Attack_Rate"] = detail["Attack_Rate"].round(3)
    detail["Rumah_Layak_Pct"] = detail["Rumah_Layak_Pct"].round(2)
    detail["Miskin_Pct"] = detail["Miskin_Pct"].round(2)
    detail["Kepadatan"] = detail["Kepadatan"].round(2)

    detail = detail.rename(columns={
        "Wilayah": "Wilayah",
        "Tipe": "Tipe",
        "Populasi": "Populasi",
        "Kasus_TBC": "Kasus TBC",
        "Prevalensi": "Prevalensi (/100k)",
        "Attack_Rate": "Attack Rate (%)",
        "Rumah_Layak_Pct": "Rumah Layak (%)",
        "Miskin_Pct": "Kemiskinan (%)",
        "Kepadatan": "Kepadatan (jiwa/km²)"
    })

    # Warna dinamis kayak styleInterval di Shiny
    js_background = JsCode("""
    function(params) {
        let col = params.colDef.field;
        let v = parseFloat(params.value);
        if (col === 'Prevalensi (/100k)') {
            if (v < 300) return {'backgroundColor': '#E8F5E9'};
            else if (v < 500) return {'backgroundColor': '#FFF9C4'};
            else if (v < 700) return {'backgroundColor': '#FFCCBC'};
            else return {'backgroundColor': '#EF9A9A'};
        }
        if (col === 'Attack Rate (%)') {
            if (v < 0.3) return {'backgroundColor': '#E8F5E9'};
            else if (v < 0.5) return {'backgroundColor': '#FFF9C4'};
            else if (v < 0.7) return {'backgroundColor': '#FFCCBC'};
            else return {'backgroundColor': '#EF9A9A'};
        }
    }
    """)

    gb = GridOptionsBuilder.from_dataframe(detail)
    gb.configure_pagination(paginationAutoPageSize=False, paginationPageSize=10)
    gb.configure_columns(detail.columns, cellStyle=js_background)
    grid_options = gb.build()

    AgGrid(
    detail,
    gridOptions=grid_options,
    fit_columns_on_grid_load=True,
    theme="material",
    height=500,
    allow_unsafe_jscode=True
)


    st.markdown("</div>", unsafe_allow_html=True)
# =================== TAB 4: ANALISIS ===================
elif selected == "Analisis":
    st.title("📊 Analisis & Visualisasi")

    plot_type = st.selectbox(
        "Pilih Jenis Grafik",
        [
            "Bar Chart Prevalensi",
            "Scatter: Layak Huni vs Prevalensi",
            "Scatter: Kepadatan vs Prevalensi",
            "Scatter: Kemiskinan vs Prevalensi",
            "Distribusi Jumlah Kasus",
            "Distribusi Kemiskinan",
            "Distribusi Kepadatan",
            "Distribusi Rumah Layak",
            "Perbandingan Kota vs Kabupaten"
        ]
    )

    sort_order = st.radio("Urutkan:", ["Tertinggi ke Terendah", "Terendah ke Tertinggi"], horizontal=True)
    top_n = st.slider("Tampilkan N Wilayah Teratas:", min_value=5, max_value=27, value=27)

    df = data.sort_values("Prevalensi", ascending=(sort_order=="Terendah ke Tertinggi")).head(top_n)

    if plot_type == "Bar Chart Prevalensi":
        fig = px.bar(df, x="Wilayah", y="Prevalensi", color="Prevalensi",
                     color_continuous_scale="RdPu", title="Prevalensi TBC per Wilayah")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Scatter: Layak Huni vs Prevalensi":
        fig = px.scatter(df, x="Rumah_Layak_Pct", y="Prevalensi", color="Prevalensi",
                         color_continuous_scale="Purples", title="Hubungan Rumah Layak Huni dan Prevalensi TBC",
                         trendline="ols")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Scatter: Kepadatan vs Prevalensi":
        fig = px.scatter(df, x="Kepadatan", y="Prevalensi", color="Prevalensi",
                         color_continuous_scale="Magma", title="Hubungan Kepadatan dan Prevalensi TBC",
                         trendline="ols")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Scatter: Kemiskinan vs Prevalensi":
        fig = px.scatter(df, x="Miskin_Pct", y="Prevalensi", color="Prevalensi",
                         color_continuous_scale="OrRd", title="Hubungan Kemiskinan dan Prevalensi TBC",
                         trendline="ols")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Distribusi Jumlah Kasus":
        fig = px.histogram(df, x="Kasus_TBC", nbins=15, color_discrete_sequence=["#932f60"],
                           title="Distribusi Jumlah Kasus TBC")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Distribusi Kemiskinan":
        fig = px.histogram(df, x="Miskin_Pct", nbins=15, color_discrete_sequence=["#F39C12"],
                           title="Distribusi Persentase Kemiskinan")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Distribusi Kepadatan":
        fig = px.histogram(df, x="Kepadatan", nbins=15, color_discrete_sequence=["#9B59B6"],
                           title="Distribusi Kepadatan Penduduk")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Distribusi Rumah Layak":
        fig = px.histogram(df, x="Rumah_Layak_Pct", nbins=15, color_discrete_sequence=["#27AE60"],
                           title="Distribusi Rumah Layak Huni")
        st.plotly_chart(fig, use_container_width=True)

    elif plot_type == "Perbandingan Kota vs Kabupaten":
        fig = px.box(df, x="Tipe", y="Prevalensi", color="Tipe",
                     color_discrete_sequence=["#ed8eb8", "#932f60"],
                     title="Perbandingan Kota dan Kabupaten")
        st.plotly_chart(fig, use_container_width=True)


    # Plot tambahan: Top 10 Wilayah
    top10 = data.sort_values("Prevalensi", ascending=False).head(10)
    fig2 = px.bar(top10, x="Wilayah", y="Prevalensi", color="Prevalensi",
                  color_continuous_scale="Reds", title="Top 10 Wilayah Prevalensi Tertinggi")
    st.plotly_chart(fig2, use_container_width=True)

    # Plot tambahan: Matriks Korelasi
    st.markdown("### Matriks Korelasi Antar Variabel")
    corr_cols = ["Prevalensi", "Miskin_Pct", "Kepadatan", "Rumah_Layak_Pct"]
    corr = data[corr_cols].corr().round(2)
    fig_corr, ax = plt.subplots()
    sns.heatmap(corr, annot=True, cmap="coolwarm", ax=ax)
    st.pyplot(fig_corr)

# =================== TAB 5: PETA ===================
elif selected == "Peta":
    st.title("🗺️ Peta Distribusi TBC Jawa Barat")

    variable = st.selectbox(
        "Pilih Variabel Peta",
        ["Prevalensi", "Kasus_TBC", "Miskin_Pct", "Kepadatan"]
    )

    color_scheme = st.selectbox(
        "Pilih Skema Warna",
        ["Blues", "Reds", "Greens", "Purples"]
    )

    # --- Load shapefile ---
    batas = gpd.read_file("gadm41_IDN_2.shp")
    batas_jabar = batas[batas["NAME_1"].str.contains("West Java|Jawa Barat", case=False, na=False)]

    # --- Samakan format nama wilayah ---
    batas_jabar["NAME_2"] = (
        batas_jabar["NAME_2"]
        .str.upper()
        .str.replace("KOTA ", "")
        .str.replace("KABUPATEN ", "")
        .str.strip()
    )
    data["Wilayah_Clean"] = (
        data["Wilayah"]
        .str.upper()
        .str.replace("KOTA ", "")
        .str.replace("KABUPATEN ", "")
        .str.strip()
    )

    # --- Gabungkan data dengan shapefile ---
    merged = batas_jabar.merge(data, how="left", left_on="NAME_2", right_on="Wilayah_Clean")

    # --- Pastikan kolom numerik ---
    val = pd.to_numeric(merged[variable], errors="coerce")
    merged["val"] = val

    # --- Setup map ---
    m = folium.Map(location=[-6.9, 107.6], zoom_start=8, tiles="CartoDB positron")

    # --- Pilih colormap sesuai pilihan user ---
    if color_scheme == "Blues":
        selected_palette = branca.colormap.linear.Blues_09
    elif color_scheme == "Reds":
        selected_palette = branca.colormap.linear.Reds_09
    elif color_scheme == "Greens":
        selected_palette = branca.colormap.linear.Greens_09
    elif color_scheme == "Purples":
        selected_palette = branca.colormap.linear.Purples_09
    else:
        selected_palette = branca.colormap.linear.Blues_09

    colormap = selected_palette.scale(val.min(), val.max())
    colormap.caption = variable

    # --- Tambahkan poligon dan tooltip ---
    folium.GeoJson(
        merged,
	style_function=lambda feature: {
  	  "fillColor": colormap(feature["properties"]["val"])
 	   if feature["properties"]["val"] is not None
 	   else "#d3d3d3",   # warna abu default buat NA
       	   "color": "white",
    	   "weight": 1.2,
           "fillOpacity": 0.95,   # 🔥 bikin warnanya lebih solid
           "opacity": 1,          # 🔥 outline lebih jelas
	},
        tooltip=folium.features.GeoJsonTooltip(
            fields=["NAME_2", variable],
            aliases=["Wilayah:", f"{variable}:"],
            localize=True,
            sticky=True,
            labels=True,
            style=(
                "background-color: rgba(255, 255, 255, 0.8); "
                "border-radius: 6px; padding: 6px 10px; color: #000;"
            ),
        ),
        name="Distribusi TBC",
    ).add_to(m)

    # --- Tambahkan legenda ---
    colormap.add_to(m)

    # --- Tampilkan di Streamlit ---
    st_folium(m, width=1200, height=650)

# =================== TAB 6: INTERPRETASI ===================
elif selected == "Interpretasi":
    st.title("🧠 Kesimpulan & Rekomendasi")

    df = data.copy()

    if all(col in df.columns for col in ["Prevalensi", "Kasus_TBC", "Populasi"]):
        wilayah_max = df.loc[df["Prevalensi"].idxmax(), "Wilayah"]
        prev_max = round(df["Prevalensi"].max(), 2)
        wilayah_min = df.loc[df["Prevalensi"].idxmin(), "Wilayah"]
        prev_min = round(df["Prevalensi"].min(), 2)

        def interpret_cor(r):
            if pd.isna(r):
                return "-"
            abs_r = abs(r)
            strength = "Kuat" if abs_r >= 0.7 else "Sedang" if abs_r >= 0.4 else "Lemah"
            direction = "Positif" if r > 0 else "Negatif"
            return f"{direction} - {strength}"

        cor_sanitasi = df["Prevalensi"].corr(df["Rumah_Layak_Pct"]) if "Rumah_Layak_Pct" in df.columns else None
        cor_kemiskinan = df["Prevalensi"].corr(df["Miskin_Pct"]) if "Miskin_Pct" in df.columns else None
        cor_kepadatan = df["Prevalensi"].corr(df["Kepadatan"]) if "Kepadatan" in df.columns else None

        avg_kota = df[df["Tipe"].str.contains("Kota", case=False)]["Prevalensi"].mean() if "Tipe" in df.columns else None
        avg_kab = df[df["Tipe"].str.contains("Kab", case=False)]["Prevalensi"].mean() if "Tipe" in df.columns else None

        html_content = f"""
<h3 style='color: #0D1B2A; border-bottom: 2px solid #0D1B2A; padding-bottom: 10px;'>Temuan Utama</h3>

<div style='background: #E8F4F8; padding: 15px; border-radius: 5px; margin: 15px 0;'>
    <h4 style='color: #0D1B2A;'>Gambaran Umum</h4>
    <ul style='line-height: 1.8;'>
        <li><strong>Total Populasi:</strong> {df["Populasi"].sum():,.0f} jiwa</li>
        <li><strong>Total Kasus TBC:</strong> {df["Kasus_TBC"].sum():,.0f} kasus</li>
        <li><strong>Crude Prevalence Rate:</strong> {round((df["Kasus_TBC"].sum() / df["Populasi"].sum()) * 100000, 2)} per 100.000 penduduk</li>
        <li><strong>Prevalensi Rata-rata:</strong> {round(df["Prevalensi"].mean(), 2)} per 100.000 penduduk</li>
    </ul>
</div>

<div style='background: #FFE8E8; padding: 15px; border-radius: 5px; margin: 15px 0;'>
    <h4 style='color: #C62828;'>Wilayah Prioritas</h4>
    <ul style='line-height: 1.8;'>
        <li><strong>Prevalensi Tertinggi:</strong> <span style='color: #C62828; font-weight: bold;'>{wilayah_max}</span> ({prev_max})</li>
        <li><strong>Prevalensi Terendah:</strong> <span style='color: #2E7D32; font-weight: bold;'>{wilayah_min}</span> ({prev_min})</li>
    </ul>
</div>

<div style='background: #F3E5F5; padding: 15px; border-radius: 5px; margin: 15px 0;'>
    <h4 style='color: #0D1B2A;'>Perbandingan Tipe Wilayah</h4>
    <ul style='line-height: 1.8;'>
        <li><strong>Prevalensi Rata-rata Kota:</strong> {round(avg_kota, 2) if avg_kota else '-'} </li>
        <li><strong>Prevalensi Rata-rata Kabupaten:</strong> {round(avg_kab, 2) if avg_kab else '-'} </li>
    </ul>
</div>

<div style='background: #FFF9E6; padding: 15px; border-radius: 5px; margin: 15px 0;'>
    <h4 style='color: #0D1B2A;'>Analisis Faktor Risiko</h4>
    <table style='width:100%; border-collapse: collapse;'>
        <tr style='background:#FFF; border-bottom:2px solid #0D1B2A;'>
            <th style='padding:10px;'>Variabel</th>
            <th style='padding:10px;'>Korelasi</th>
            <th style='padding:10px;'>Interpretasi</th>
        </tr>
        <tr><td>Rumah Layak Huni</td><td>{round(cor_sanitasi, 3) if cor_sanitasi else '-'}</td><td>{interpret_cor(cor_sanitasi)}</td></tr>
        <tr><td>Kemiskinan</td><td>{round(cor_kemiskinan, 3) if cor_kemiskinan else '-'}</td><td>{interpret_cor(cor_kemiskinan)}</td></tr>
        <tr><td>Kepadatan Penduduk</td><td>{round(cor_kepadatan, 3) if cor_kepadatan else '-'}</td><td>{interpret_cor(cor_kepadatan)}</td></tr>
    </table>
</div>
"""
        st.markdown(html_content, unsafe_allow_html=True)
    else:
        st.warning("Data tidak lengkap untuk melakukan interpretasi.")
