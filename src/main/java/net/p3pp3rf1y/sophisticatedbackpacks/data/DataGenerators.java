package net.p3pp3rf1y.sophisticatedbackpacks.data;

import net.minecraft.core.HolderLookup;
import net.minecraft.core.registries.Registries;
import net.neoforged.neoforge.common.data.BlockTagsProvider;
import net.neoforged.neoforge.data.event.GatherDataEvent;
import net.neoforged.neoforge.data.event.GatherDataRegistryEntriesEvent;

public class DataGenerators {
	private DataGenerators() {
	}

	public static void gatherRegistryEntries(GatherDataRegistryEntriesEvent evt) {
		evt.add(Registries.LOOT_TABLE, new BackpackLootTableProvider()).recipe(BackpackRecipeProvider::new);
	}

	public static void gatherData(GatherDataEvent.Client evt) {
		evt.addProvider((packOutput, lookupProvider) -> new BlockTagsProvider(packOutput, lookupProvider) {
			@Override
			protected void addTags(HolderLookup.Provider pProvider) {
				// noop
			}
		});
		evt.addProvider(ItemTagProvider::new);
		evt.addProvider(BackpackLootModifierProvider::new);
		evt.addProvider(BackpackModelProvider::new);
	}
}
