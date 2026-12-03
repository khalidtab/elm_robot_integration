"""Example Flex protocol driven by the eLabFTW sample sheet.

The bridge uploads the sample sheet as the CSV runtime parameter "samples".
Columns: elab_id, name, Well, plus any eLabFTW extra fields. This example
uses "Well" and an optional "Volume (uL)" column (default 50 uL) and moves
each sample from the same well of a source plate to a destination plate.

The REAGENT lines below tell the bridge what to prepare: it puts a reagent
prep sheet with the totals for the run's samples into the experiment.
Format: name | per sample | per run (dead volume) | part of (a mix).

Attach this file to an eLabFTW Resource in the "Flex protocol" category.
Change labware, pipette and slots to match your deck before using it.
"""
from opentrons import protocol_api

# REAGENT: Assay buffer | 8 uL | | Master mix
# REAGENT: Detection reagent | 2 uL | | Master mix
# REAGENT: Wash buffer | 50 uL | 1 mL

metadata = {"protocolName": "eLabFTW sample transfer (example)"}
requirements = {"robotType": "Flex", "apiLevel": "2.20"}


def add_parameters(parameters: protocol_api.Parameters):
    parameters.add_csv_file(
        variable_name="samples",
        display_name="Sample sheet",
        description="Sent by the eLabFTW bridge",
    )


def run(protocol: protocol_api.ProtocolContext):
    rows = protocol.params.samples.parse_as_csv()
    header, data = rows[0], [r for r in rows[1:] if any(r)]
    col = {name: i for i, name in enumerate(header)}

    tips = protocol.load_labware("opentrons_flex_96_tiprack_200ul", "B2")
    source = protocol.load_labware("nest_96_wellplate_200ul_flat", "C2", "Samples")
    dest = protocol.load_labware("nest_96_wellplate_200ul_flat", "D2", "Destination")
    protocol.load_trash_bin("A3")
    pipette = protocol.load_instrument("flex_1channel_1000", "left", tip_racks=[tips])

    for r in data:
        well = r[col["Well"]]
        vol_txt = r[col["Volume (uL)"]] if "Volume (uL)" in col else ""
        volume = float(vol_txt) if vol_txt else 50.0
        protocol.comment(f"eLabFTW {r[col['elab_id']]}: {r[col['name']]} ({volume} uL, {well})")
        pipette.transfer(volume, source[well], dest[well], new_tip="always")
