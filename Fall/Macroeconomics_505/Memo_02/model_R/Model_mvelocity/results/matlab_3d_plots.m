% 3D surfaces of the cumulative velocity response (reads the Excel file produced in R)
file   = 'tvp_svar_sv_results.xlsx';
shocks = {'Supply', 'Demand', 'MoneyDemand'};
titles = {'supply', 'demand', 'money demand'};
for k = 1:numel(shocks)
    T = readtable(file, 'Sheet', ['3D_V_' shocks{k} '_p50']);
    date = T.date;  Z = T{:, 2:end};  h = 0:size(Z, 2) - 1;
    figure('Color', 'w', 'Position', [100 100 760 520]);
    surf(h, date, Z, 'EdgeColor', [0.3 0.3 0.3], 'EdgeAlpha', 0.25);
    xlabel('Horizon (quarters)'); ylabel('Date'); zlabel('Cumulative velocity response (%)');
    title(['Velocity after a ' titles{k} ' shock']);
    colormap(parula); colorbar; view(-35, 28); grid on; box on;
    set(gca, 'FontName', 'Times New Roman', 'FontSize', 11);
    exportgraphics(gcf, ['irf3d_velocity_' shocks{k} '.pdf'], 'ContentType', 'vector');
end
