/**
 * This software was developed and / or modified by NSF Unidata
 **/

package com.raytheon.edex.plugin.grib.decoderpostprocessors;

import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import com.raytheon.edex.plugin.grib.exception.GribException;
import com.raytheon.uf.common.dataplugin.grid.GridRecord;
import com.raytheon.uf.common.parameter.Parameter;

/**
 * Normalizes RDPS precipitation accumulated from model initialization
 * to TPrun while preserving native fixed-period accumulations.
 *
 * <pre>
 *
 * SOFTWARE HISTORY
 *
 * Date         Ticket#     Engineer        Description
 * ------------ ----------  --------------- --------------------------
 * Dec 03, 2026             Tiffany Meyer   Initial Creation
 *
 * </pre>
 */
public class RDPSPrecipPostProcessor extends DecoderPostProcessor {

    private static final Pattern TP_PATTERN =
            Pattern.compile("TP(\\d+)hr");

    private static final Set<Integer> NATIVE_PERIODS =
            Set.of(1, 3, 6, 12, 24);

    @Override
    public GridRecord[] process(GridRecord record)
            throws GribException {

        String abbreviation =
                record.getParameter().getAbbreviation();

        Matcher matcher = TP_PATTERN.matcher(abbreviation);

        if (!matcher.matches()) {
            return new GridRecord[] { record };
        }

        int accumulationHours =
                Integer.parseInt(matcher.group(1));

        int forecastSeconds =
                record.getDataTime().getFcstTime();

        // Only normalize precipitation accumulated from
        // forecast hour zero.
        if (forecastSeconds != accumulationHours * 3600) {
            return new GridRecord[] { record };
        }

        Parameter parameter = new Parameter(
                "TPrun",
                "Total Precipitation Since Model Initialization",
                record.getParameter().getUnit());

        // Preserve native fixed-period accumulations when
        // they also represent precipitation since initialization.
        if (NATIVE_PERIODS.contains(accumulationHours)) {
            GridRecord runningTotal = new GridRecord(record);
            runningTotal.setId(0);
            runningTotal.getInfo().setId(null);
            runningTotal.setMessageData(record.getMessageData());
            runningTotal.setParameter(parameter);
            runningTotal.setDataURI(null);

            return new GridRecord[] { record, runningTotal };
        }

        record.setParameter(parameter);
        record.setDataURI(null);

        return new GridRecord[] { record };
    }
}