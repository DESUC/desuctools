# RULE-057: kable_desuc HTML usa 1 decimal, ',' decimal, '.' de miles y letra 8

    Code
      cat(out)
    Output
      <table class="table" style="font-size: 8px; margin-left: auto; margin-right: auto;">
       <thead>
        <tr>
         <th> a </th>
         <th> b </th>
        </tr>
       </thead>
      <tbody>
        <tr>
         <td> 1.234,6 </td>
         <td> x </td>
        </tr>
        <tr>
         <td> 2,0 </td>
         <td> y </td>
        </tr>
      </tbody>
      </table>

# RULE-057: kable_desuc LaTeX con booktabs, caption y hold_position

    Code
      cat(out)
    Output
      \begin{table}[!h]
      \centering
      \caption{Tabla de prueba}
      \centering
      \fontsize{10}{12}\selectfont
      \begin{tabular}[t]{rl}
      \toprule
      a & b\\
      \midrule
      1.234,56 & x\\
      2,00 & y\\
      \bottomrule
      \end{tabular}
      \end{table}

