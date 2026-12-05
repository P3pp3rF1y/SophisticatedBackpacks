package net.p3pp3rf1y.sophisticatedbackpacks.data;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import net.minecraft.advancements.critereon.InventoryChangeTrigger;
import net.minecraft.advancements.critereon.ItemPredicate;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.data.PackOutput;
import net.minecraft.data.recipes.*;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.tags.ItemTags;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.*;
import net.minecraft.world.level.block.Block;
import net.minecraft.world.level.block.Blocks;
import net.minecraftforge.common.Tags;
import net.minecraftforge.common.crafting.ConditionalRecipe;
import net.minecraftforge.common.crafting.CraftingHelper;
import net.minecraftforge.common.crafting.conditions.ICondition;
import net.minecraftforge.common.crafting.conditions.ModLoadedCondition;
import net.minecraftforge.fml.ModList;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.chipped.ChippedCompat;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.compat.CompatModIds;
import net.p3pp3rf1y.sophisticatedcore.compat.chipped.BlockTransformationUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.crafting.ItemEnabledCondition;
import net.p3pp3rf1y.sophisticatedcore.crafting.ShapeBasedRecipeBuilder;
import net.p3pp3rf1y.sophisticatedcore.crafting.ShapelessBasedRecipeBuilder;
import net.p3pp3rf1y.sophisticatedcore.init.ModRecipes;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;
import net.p3pp3rf1y.sophisticatedcore.util.RegistryHelper;

import javax.annotation.Nullable;

import java.util.List;
import java.util.function.Consumer;

import static net.p3pp3rf1y.sophisticatedbackpacks.compat.CompatModIds.COMFORTS;

@SuppressWarnings("PMD.UnnecessaryImport")
public class SBPRecipeProvider extends RecipeProvider {
	private static final String HAS_UPGRADE_BASE = "has_upgrade_base";
	private static final String HAS_SMELTING_UPGRADE = "has_smelting_upgrade";

	public SBPRecipeProvider(PackOutput packOutput) {
		super(packOutput);
	}

	@Override
	protected void buildRecipes(Consumer<FinishedRecipe> consumer) {
		ShapeBasedRecipeBuilder.shaped(ModItems.BACKPACK.get(), ModItems.BASIC_BACKPACK_RECIPE_SERIALIZER.get()).pattern("SLS").pattern("SCS").pattern("LLL")
				.define('L', Tags.Items.LEATHER).define('C', Tags.Items.CHESTS_WOODEN).define('S', Tags.Items.STRING).unlockedBy("has_leather", hasLeather())
				.save(consumer);

		SpecialRecipeBuilder.special(ModItems.BACKPACK_DYE_RECIPE_SERIALIZER.get()).save(consumer, SophisticatedBackpacks.getRegistryName("backpack_dye"));
		ResourceLocation sleepingDyeId = SophisticatedBackpacks.getRL("sleeping_upgrade_dye");
		ItemEnabledCondition sleepingUpgradeEnabled = new ItemEnabledCondition(ModItems.SLEEPING_UPGRADE.get());
		ConditionalRecipe.builder().addCondition(sleepingUpgradeEnabled)
				.addRecipe(output -> SpecialRecipeBuilder.special(ModItems.SLEEPING_DYE_RECIPE_SERIALIZER.get()).save(output, sleepingDyeId.toString()))
				.build(consumer, sleepingDyeId);
		ShapeBasedRecipeBuilder.shaped(ModItems.SLEEPING_UPGRADE.get(), ModItems.SLEEPING_UPGRADE_RECIPE_SERIALIZER.get()).pattern("WWW").pattern(" B ")
				.define('W', ItemTags.WOOL).define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(recipe -> consumer.accept(new ConditionalUnlock(recipe, List.of(sleepingUpgradeEnabled))));
		if (ModList.get().isLoaded(COMFORTS)) {
			addComfortsSleepingUpgradeRecipes(consumer, sleepingUpgradeEnabled);
		}

		ShapeBasedRecipeBuilder.shaped(ModItems.DIAMOND_BACKPACK.get(), ModItems.BACKPACK_UPGRADE_RECIPE_SERIALIZER.get()).pattern("DDD").pattern("DBD")
				.pattern("DDD").define('D', Tags.Items.GEMS_DIAMOND).define('B', ModItems.GOLD_BACKPACK.get())
				.unlockedBy("has_gold_backpack", has(ModItems.GOLD_BACKPACK.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.GOLD_BACKPACK.get(), ModItems.BACKPACK_UPGRADE_RECIPE_SERIALIZER.get()).pattern("GGG").pattern("GBG")
				.pattern("GGG").define('G', Tags.Items.INGOTS_GOLD).define('B', ModItems.IRON_BACKPACK.get())
				.unlockedBy("has_iron_backpack", has(ModItems.IRON_BACKPACK.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.IRON_BACKPACK.get(), ModItems.BACKPACK_UPGRADE_RECIPE_SERIALIZER.get()).pattern("III").pattern("IBI")
				.pattern("III").define('I', Tags.Items.INGOTS_IRON).define('B', ModItems.BACKPACK.get())
				.unlockedBy("has_backpack", has(ModItems.BACKPACK.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.IRON_BACKPACK.get(), ModItems.BACKPACK_UPGRADE_RECIPE_SERIALIZER.get()).pattern(" I ").pattern("IBI")
				.pattern(" I ").define('I', Tags.Items.INGOTS_IRON).define('B', ModItems.COPPER_BACKPACK.get())
				.unlockedBy("has_copper_backpack", has(ModItems.COPPER_BACKPACK.get()))
				.save(consumer, new ResourceLocation(SophisticatedBackpacks.getRegistryName("iron_backpack_from_copper")));

		ShapeBasedRecipeBuilder.shaped(ModItems.COPPER_BACKPACK.get(), ModItems.BACKPACK_UPGRADE_RECIPE_SERIALIZER.get()).pattern("CCC").pattern("CBC")
				.pattern("CCC").define('C', Tags.Items.INGOTS_COPPER).define('B', ModItems.BACKPACK.get())
				.unlockedBy("has_backpack", has(ModItems.BACKPACK.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.PICKUP_UPGRADE.get()).pattern(" P ").pattern("SBS").pattern("RRR").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('S', Tags.Items.STRING).define('P', Blocks.STICKY_PISTON)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.UPGRADE_BASE.get()).pattern("SIS").pattern("ILI").pattern("SIS").define('L', Tags.Items.LEATHER)
				.define('I', Tags.Items.INGOTS_IRON).define('S', Tags.Items.STRING).unlockedBy("has_leather", hasLeather()).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_PICKUP_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GPG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('P', ModItems.PICKUP_UPGRADE.get()).unlockedBy("has_pickup_upgrade", has(ModItems.PICKUP_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.FILTER_UPGRADE.get()).pattern("RSR").pattern("SBS").pattern("RSR").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('S', Tags.Items.STRING).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_FILTER_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("GPG").pattern("RRR")
				.define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE).define('P', ModItems.FILTER_UPGRADE.get())
				.unlockedBy("has_filter_upgrade", has(ModItems.FILTER_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.MAGNET_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("EIE").pattern("IPI")
				.pattern("R L").define('E', Tags.Items.ENDER_PEARLS).define('I', Tags.Items.INGOTS_IRON).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('L', Tags.Items.GEMS_LAPIS).define('P', ModItems.PICKUP_UPGRADE.get())
				.unlockedBy("has_pickup_upgrade", has(ModItems.PICKUP_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_MAGNET_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("EIE").pattern("IPI")
				.pattern("R L").define('E', Tags.Items.ENDER_PEARLS).define('I', Tags.Items.INGOTS_IRON).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('L', Tags.Items.GEMS_LAPIS).define('P', ModItems.ADVANCED_PICKUP_UPGRADE.get())
				.unlockedBy("has_advanced_pickup_upgrade", has(ModItems.ADVANCED_PICKUP_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_MAGNET_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GMG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('M', ModItems.MAGNET_UPGRADE.get()).unlockedBy("has_magnet_upgrade", has(ModItems.MAGNET_UPGRADE.get()))
				.save(consumer, new ResourceLocation(SophisticatedBackpacks.getRegistryName("advanced_magnet_upgrade_from_basic")));

		ShapeBasedRecipeBuilder.shaped(ModItems.FEEDING_UPGRADE.get()).pattern(" C ").pattern("ABM").pattern(" E ").define('B', ModItems.UPGRADE_BASE.get())
				.define('C', Items.GOLDEN_CARROT).define('A', Items.GOLDEN_APPLE).define('M', Items.GLISTERING_MELON_SLICE).define('E', Tags.Items.ENDER_PEARLS)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.COMPACTING_UPGRADE.get()).pattern("IPI").pattern("PBP").pattern("RPR").define('B', ModItems.UPGRADE_BASE.get())
				.define('I', Tags.Items.INGOTS_IRON).define('P', Items.PISTON).define('R', Tags.Items.DUSTS_REDSTONE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_COMPACTING_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GCG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('C', ModItems.COMPACTING_UPGRADE.get()).unlockedBy("has_compacting_upgrade", has(ModItems.COMPACTING_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.VOID_UPGRADE.get()).pattern(" E ").pattern("OBO").pattern("ROR").define('B', ModItems.UPGRADE_BASE.get())
				.define('E', Tags.Items.ENDER_PEARLS).define('O', Tags.Items.OBSIDIAN).define('R', Tags.Items.DUSTS_REDSTONE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_VOID_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GVG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('V', ModItems.VOID_UPGRADE.get()).unlockedBy("has_void_upgrade", has(ModItems.VOID_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.RESTOCK_UPGRADE.get()).pattern(" P ").pattern("IBI").pattern("RCR").define('B', ModItems.UPGRADE_BASE.get())
				.define('C', Tags.Items.CHESTS_WOODEN).define('I', Tags.Items.INGOTS_IRON).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('P', Items.STICKY_PISTON).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_RESTOCK_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GVG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('V', ModItems.RESTOCK_UPGRADE.get()).unlockedBy("has_restock_upgrade", has(ModItems.RESTOCK_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.DEPOSIT_UPGRADE.get()).pattern(" P ").pattern("IBI").pattern("RCR").define('B', ModItems.UPGRADE_BASE.get())
				.define('C', Tags.Items.CHESTS_WOODEN).define('I', Tags.Items.INGOTS_IRON).define('R', Tags.Items.DUSTS_REDSTONE).define('P', Items.PISTON)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_DEPOSIT_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GVG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('V', ModItems.DEPOSIT_UPGRADE.get()).unlockedBy("has_deposit_upgrade", has(ModItems.DEPOSIT_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.REFILL_UPGRADE.get()).pattern(" E ").pattern("IBI").pattern("RCR").define('B', ModItems.UPGRADE_BASE.get())
				.define('C', Tags.Items.CHESTS_WOODEN).define('I', Tags.Items.INGOTS_IRON).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('E', Tags.Items.ENDER_PEARLS).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_REFILL_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GFG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('F', ModItems.REFILL_UPGRADE.get()).unlockedBy("has_refill_upgrade", has(ModItems.REFILL_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.INCEPTION_UPGRADE.get()).pattern("ESE").pattern("DBD").pattern("EDE").define('B', ModItems.UPGRADE_BASE.get())
				.define('S', Tags.Items.NETHER_STARS).define('D', Tags.Items.GEMS_DIAMOND).define('E', Items.ENDER_EYE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.EVERLASTING_UPGRADE.get()).pattern("CSC").pattern("SBS").pattern("CSC").define('B', ModItems.UPGRADE_BASE.get())
				.define('S', Tags.Items.NETHER_STARS).define('C', Items.END_CRYSTAL).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.SMELTING_UPGRADE.get()).pattern("RIR").pattern("IBI").pattern("RFR").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('I', Tags.Items.INGOTS_IRON).define('F', Items.FURNACE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.AUTO_SMELTING_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("DHD").pattern("RSH")
				.pattern("GHG").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('H', Items.HOPPER).define('S', ModItems.SMELTING_UPGRADE.get()).unlockedBy(HAS_SMELTING_UPGRADE, has(ModItems.SMELTING_UPGRADE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.CRAFTING_UPGRADE.get()).pattern(" T ").pattern("IBI").pattern(" C ").define('B', ModItems.UPGRADE_BASE.get())
				.define('C', Tags.Items.CHESTS).define('I', Tags.Items.INGOTS_IRON).define('T', Items.CRAFTING_TABLE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STONECUTTER_UPGRADE.get()).pattern(" S ").pattern("IBI").pattern(" R ").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('I', Tags.Items.INGOTS_IRON).define('S', Items.STONECUTTER)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_STARTER_TIER.get()).pattern("CCC").pattern("CBC").pattern("CCC")
				.define('B', ModItems.UPGRADE_BASE.get()).define('C', Tags.Items.STORAGE_BLOCKS_COPPER)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_1.get()).pattern("III").pattern("IBI").pattern("III")
				.define('B', ModItems.UPGRADE_BASE.get()).define('I', Tags.Items.STORAGE_BLOCKS_IRON)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_1.get()).pattern(" I ").pattern("ISI").pattern(" I ")
				.define('S', ModItems.STACK_UPGRADE_STARTER_TIER.get()).define('I', Tags.Items.STORAGE_BLOCKS_IRON)
				.unlockedBy("has_stack_upgrade_starter_tier", has(ModItems.STACK_UPGRADE_STARTER_TIER.get()))
				.save(consumer, SophisticatedBackpacks.getRL("stack_upgrade_tier_1_from_starter"));

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_2.get()).pattern("GGG").pattern("GSG").pattern("GGG")
				.define('S', ModItems.STACK_UPGRADE_TIER_1.get()).define('G', Tags.Items.STORAGE_BLOCKS_GOLD)
				.unlockedBy("has_stack_upgrade_tier_1", has(ModItems.STACK_UPGRADE_TIER_1.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_3.get()).pattern("DDD").pattern("DSD").pattern("DDD")
				.define('S', ModItems.STACK_UPGRADE_TIER_2.get()).define('D', Tags.Items.STORAGE_BLOCKS_DIAMOND)
				.unlockedBy("has_stack_upgrade_tier_2", has(ModItems.STACK_UPGRADE_TIER_2.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_4.get()).pattern("NNN").pattern("NSN").pattern("NNN")
				.define('S', ModItems.STACK_UPGRADE_TIER_3.get()).define('N', Tags.Items.STORAGE_BLOCKS_NETHERITE)
				.unlockedBy("has_stack_upgrade_tier_3", has(ModItems.STACK_UPGRADE_TIER_3.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_1_CONVERSION.get()).pattern(" I ").pattern("ILI").pattern(" I ")
				.define('L', Items.LEATHER).define('I', Tags.Items.STORAGE_BLOCKS_IRON)
				.unlockedBy("has_stack_upgrade_starter_tier", has(ModItems.STACK_UPGRADE_STARTER_TIER.get())).save(consumer);
		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_2_CONVERSION.get()).pattern("GGG").pattern("GSG").pattern("GGG")
				.define('S', ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_1_CONVERSION.get()).define('G', Tags.Items.STORAGE_BLOCKS_GOLD)
				.unlockedBy("has_stack_upgrade_starter_tier_to_tier_1_conversion", has(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_1_CONVERSION.get()))
				.save(consumer);
		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_3_CONVERSION.get()).pattern("DDD").pattern("DSD").pattern("DDD")
				.define('S', ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_2_CONVERSION.get()).define('D', Tags.Items.STORAGE_BLOCKS_DIAMOND)
				.unlockedBy("has_stack_upgrade_starter_tier_to_tier_2_conversion", has(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_2_CONVERSION.get()))
				.save(consumer);
		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_4_CONVERSION.get()).pattern("NNN").pattern("NSN").pattern("NNN")
				.define('S', ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_3_CONVERSION.get()).define('N', Tags.Items.STORAGE_BLOCKS_NETHERITE)
				.unlockedBy("has_stack_upgrade_starter_tier_to_tier_3_conversion", has(ModItems.STACK_UPGRADE_STARTER_TIER_TO_TIER_3_CONVERSION.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_1_TO_TIER_2_CONVERSION.get()).pattern("GGG").pattern("GLG").pattern("GGG")
				.define('L', Items.LEATHER).define('G', Tags.Items.STORAGE_BLOCKS_GOLD)
				.unlockedBy("has_stack_upgrade_tier_1", has(ModItems.STACK_UPGRADE_TIER_1.get())).save(consumer);
		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_1_TO_TIER_3_CONVERSION.get()).pattern("DDD").pattern("DSD").pattern("DDD")
				.define('S', ModItems.STACK_UPGRADE_TIER_1_TO_TIER_2_CONVERSION.get()).define('D', Tags.Items.STORAGE_BLOCKS_DIAMOND)
				.unlockedBy("has_stack_upgrade_tier_1_to_tier_2_conversion", has(ModItems.STACK_UPGRADE_TIER_1_TO_TIER_2_CONVERSION.get())).save(consumer);
		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_1_TO_TIER_4_CONVERSION.get()).pattern("NNN").pattern("NSN").pattern("NNN")
				.define('S', ModItems.STACK_UPGRADE_TIER_1_TO_TIER_3_CONVERSION.get()).define('N', Tags.Items.STORAGE_BLOCKS_NETHERITE)
				.unlockedBy("has_stack_upgrade_tier_1_to_tier_3_conversion", has(ModItems.STACK_UPGRADE_TIER_1_TO_TIER_3_CONVERSION.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_2_TO_TIER_3_CONVERSION.get()).pattern("DDD").pattern("DLD").pattern("DDD")
				.define('L', Items.LEATHER).define('D', Tags.Items.STORAGE_BLOCKS_DIAMOND)
				.unlockedBy("has_stack_upgrade_tier_2", has(ModItems.STACK_UPGRADE_TIER_2.get())).save(consumer);
		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_2_TO_TIER_4_CONVERSION.get()).pattern("NNN").pattern("NSN").pattern("NNN")
				.define('S', ModItems.STACK_UPGRADE_TIER_2_TO_TIER_3_CONVERSION.get()).define('N', Tags.Items.STORAGE_BLOCKS_NETHERITE)
				.unlockedBy("has_stack_upgrade_tier_2_to_tier_3_conversion", has(ModItems.STACK_UPGRADE_TIER_2_TO_TIER_3_CONVERSION.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_TIER_3_TO_TIER_4_CONVERSION.get()).pattern("NNN").pattern("NLN").pattern("NNN")
				.define('L', Items.LEATHER).define('N', Tags.Items.STORAGE_BLOCKS_NETHERITE)
				.unlockedBy("has_stack_upgrade_tier_3", has(ModItems.STACK_UPGRADE_TIER_3.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_UPGRADE_OMEGA_TIER.get()).pattern("SSS").pattern("SSS").pattern("SSS")
				.define('S', ModItems.STACK_UPGRADE_TIER_4.get()).unlockedBy("has_stack_upgrade_tier_4", has(ModItems.STACK_UPGRADE_TIER_4.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_DOWNGRADE_TIER_1.get()).pattern("SFS").pattern("SBS").pattern("FSF").define('S', Tags.Items.RODS_WOODEN)
				.define('F', Items.FLINT).define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_DOWNGRADE_TIER_2.get()).pattern("FSF").pattern("SBS").pattern("FSF").define('S', Tags.Items.RODS_WOODEN)
				.define('F', Items.FLINT).define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.STACK_DOWNGRADE_TIER_3.get()).pattern("SFS").pattern("FBF").pattern("FSF").define('S', Tags.Items.RODS_WOODEN)
				.define('F', Items.FLINT).define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.JUKEBOX_UPGRADE.get()).pattern(" J ").pattern("IBI").pattern(" R ").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('I', Tags.Items.INGOTS_IRON).define('J', Items.JUKEBOX)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_JUKEBOX_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GJG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('J', ModItems.JUKEBOX_UPGRADE.get()).unlockedBy("has_jukebox_upgrade", has(ModItems.JUKEBOX_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.TOOL_SWAPPER_UPGRADE.get()).pattern("RWR").pattern("PBA").pattern("ISI")
				.define('B', ModItems.UPGRADE_BASE.get()).define('S', Items.WOODEN_SHOVEL).define('P', Items.WOODEN_PICKAXE).define('A', Items.WOODEN_AXE)
				.define('W', Items.WOODEN_SWORD).define('I', Tags.Items.INGOTS_IRON).define('R', Tags.Items.DUSTS_REDSTONE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_TOOL_SWAPPER_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ")
				.pattern("GVG").pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('V', ModItems.TOOL_SWAPPER_UPGRADE.get()).unlockedBy("has_tool_swapper_upgrade", has(ModItems.TOOL_SWAPPER_UPGRADE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.TANK_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("GGG").pattern("GBG").pattern("GGG")
				.define('G', Tags.Items.GLASS).define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_FEEDING_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GVG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('V', ModItems.FEEDING_UPGRADE.get()).unlockedBy("has_feeding_upgrade", has(ModItems.FEEDING_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.BATTERY_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("GRG").pattern("RBR")
				.pattern("GRG").define('R', Tags.Items.STORAGE_BLOCKS_REDSTONE).define('G', Tags.Items.INGOTS_GOLD).define('B', ModItems.UPGRADE_BASE.get())
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.PUMP_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("GUG").pattern("PBS").pattern("GUG")
				.define('U', Items.BUCKET).define('G', Tags.Items.GLASS).define('P', Items.PISTON).define('S', Items.STICKY_PISTON)
				.define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_PUMP_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("DID").pattern("GPG")
				.pattern("RRR").define('I', Items.DISPENSER).define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD)
				.define('R', Tags.Items.DUSTS_REDSTONE).define('P', ModItems.PUMP_UPGRADE.get())
				.unlockedBy("has_pump_upgrade", has(ModItems.PUMP_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.XP_PUMP_UPGRADE.get()).pattern("RER").pattern("CPC").pattern("RER").define('R', Tags.Items.DUSTS_REDSTONE)
				.define('E', Items.ENDER_EYE).define('C', Items.EXPERIENCE_BOTTLE).define('P', ModItems.ADVANCED_PUMP_UPGRADE.get())
				.unlockedBy("has_advanced_pump_upgrade", has(ModItems.ADVANCED_PUMP_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.SMOKING_UPGRADE.get()).pattern("RIR").pattern("IBI").pattern("RSR").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('I', Tags.Items.INGOTS_IRON).define('S', Items.SMOKER)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.SMOKING_UPGRADE.get()).pattern(" L ").pattern("LSL").pattern(" L ").define('S', ModItems.SMELTING_UPGRADE.get())
				.define('L', ItemTags.LOGS).unlockedBy(HAS_SMELTING_UPGRADE, has(ModItems.SMELTING_UPGRADE.get()))
				.save(consumer, SophisticatedBackpacks.getRL("smoking_upgrade_from_smelting_upgrade"));

		ShapeBasedRecipeBuilder.shaped(ModItems.AUTO_SMOKING_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("DHD").pattern("RSH")
				.pattern("GHG").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('H', Items.HOPPER).define('S', ModItems.SMOKING_UPGRADE.get()).unlockedBy("has_smoking_upgrade", has(ModItems.SMOKING_UPGRADE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.AUTO_SMOKING_UPGRADE.get()).pattern(" L ").pattern("LSL").pattern(" L ")
				.define('S', ModItems.AUTO_SMELTING_UPGRADE.get()).define('L', ItemTags.LOGS)
				.unlockedBy("has_auto_smelting_upgrade", has(ModItems.AUTO_SMELTING_UPGRADE.get()))
				.save(consumer, SophisticatedBackpacks.getRL("auto_smoking_upgrade_from_auto_smelting_upgrade"));

		ShapeBasedRecipeBuilder.shaped(ModItems.BLASTING_UPGRADE.get()).pattern("RIR").pattern("IBI").pattern("RFR").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('I', Tags.Items.INGOTS_IRON).define('F', Items.BLAST_FURNACE)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.BLASTING_UPGRADE.get()).pattern("III").pattern("ISI").pattern("TTT")
				.define('S', ModItems.SMELTING_UPGRADE.get()).define('I', Tags.Items.INGOTS_IRON).define('T', Items.SMOOTH_STONE)
				.unlockedBy(HAS_SMELTING_UPGRADE, has(ModItems.SMELTING_UPGRADE.get()))
				.save(consumer, SophisticatedBackpacks.getRL("blasting_upgrade_from_smelting_upgrade"));

		ShapeBasedRecipeBuilder.shaped(ModItems.AUTO_BLASTING_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("DHD").pattern("RSH")
				.pattern("GHG").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('H', Items.HOPPER).define('S', ModItems.BLASTING_UPGRADE.get()).unlockedBy("has_blasting_upgrade", has(ModItems.BLASTING_UPGRADE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.AUTO_BLASTING_UPGRADE.get()).pattern("III").pattern("ISI").pattern("TTT")
				.define('S', ModItems.AUTO_SMELTING_UPGRADE.get()).define('I', Tags.Items.INGOTS_IRON).define('T', Items.SMOOTH_STONE)
				.unlockedBy("has_auto_smelting_upgrade", has(ModItems.AUTO_SMELTING_UPGRADE.get()))
				.save(consumer, SophisticatedBackpacks.getRL("auto_blasting_upgrade_from_auto_smelting_upgrade"));

		ShapeBasedRecipeBuilder.shaped(ModItems.ANVIL_UPGRADE.get()).pattern("ADA").pattern("IBI").pattern(" C ").define('A', Items.ANVIL)
				.define('D', Tags.Items.GEMS_DIAMOND).define('I', Tags.Items.INGOTS_IRON).define('B', ModItems.UPGRADE_BASE.get())
				.define('C', Tags.Items.CHESTS_WOODEN).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.SMITHING_UPGRADE.get()).pattern(" S ").pattern("IBI").pattern(" C ").define('S', Items.SMITHING_TABLE)
				.define('I', Tags.Items.INGOTS_IRON).define('B', ModItems.UPGRADE_BASE.get()).define('C', Tags.Items.CHESTS_WOODEN)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ALCHEMY_UPGRADE.get()).pattern("TGF").pattern("IBI").pattern("RPR").define('T', Items.GHAST_TEAR)
				.define('G', Items.GLASS_BOTTLE).define('F', Items.FERMENTED_SPIDER_EYE).define('R', Items.BLAZE_ROD).define('P', Items.ENDER_PEARL)
				.define('I', Tags.Items.INGOTS_IRON).define('B', ModItems.UPGRADE_BASE.get()).unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
				.save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_ALCHEMY_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern(" D ").pattern("GAG")
				.pattern("RRR").define('D', Tags.Items.GEMS_DIAMOND).define('G', Tags.Items.INGOTS_GOLD).define('R', Tags.Items.DUSTS_REDSTONE)
				.define('A', ModItems.ALCHEMY_UPGRADE.get()).unlockedBy("has_alchemy_upgrade", has(ModItems.ALCHEMY_UPGRADE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.MOB_CATCHER_UPGRADE.get()).pattern(" E ").pattern("IBI").pattern("L L").define('E', Tags.Items.ENDER_PEARLS)
				.define('I', Tags.Items.INGOTS_IRON).define('B', ModItems.UPGRADE_BASE.get()).define('L', Items.LEAD)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).save(consumer);

		ShapeBasedRecipeBuilder.shaped(ModItems.ADVANCED_MOB_CATCHER_UPGRADE.get(), ModRecipes.UPGRADE_NEXT_TIER_SERIALIZER.get()).pattern("HDE").pattern("GBG")
				.pattern("SSS").define('H', Items.WITHER_SKELETON_SKULL).define('D', Tags.Items.GEMS_DIAMOND).define('E', Items.ENDER_EYE)
				.define('G', Tags.Items.INGOTS_GOLD).define('B', ModItems.MOB_CATCHER_UPGRADE.get()).define('S', Blocks.SOUL_SAND)
				.unlockedBy("has_mob_catcher_upgrade", has(ModItems.MOB_CATCHER_UPGRADE.get())).save(consumer);

		new SmithingTransformRecipeBuilder(ModItems.SMITHING_BACKPACK_UPGRADE_RECIPE_SERIALIZER.get(), Ingredient.of(Items.NETHERITE_UPGRADE_SMITHING_TEMPLATE),
				Ingredient.of(ModItems.DIAMOND_BACKPACK.get()), Ingredient.of(Items.NETHERITE_INGOT), RecipeCategory.MISC, ModItems.NETHERITE_BACKPACK.get())
				.unlocks("has_diamond_backpack", has(ModItems.DIAMOND_BACKPACK.get()))
				.save(consumer, RegistryHelper.getItemKey(ModItems.NETHERITE_BACKPACK.get()));

		addChippedUpgradeRecipes(consumer);
	}

	private static void addComfortsSleepingUpgradeRecipes(Consumer<FinishedRecipe> consumer, ItemEnabledCondition sleepingUpgradeEnabled) {
		ModLoadedCondition comfortsLoaded = new ModLoadedCondition(COMFORTS);
		for (DyeColor dye : DyeColor.values()) {
			ResourceLocation bagId = new ResourceLocation(COMFORTS, "sleeping_bag_" + dye.getName());
			Item bag = BuiltInRegistries.ITEM.getOptional(bagId).orElseThrow(() -> new IllegalStateException("Missing Comforts item " + bagId));
			ItemStack result = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
			SleepingUpgradeItem.setColor(result, ColorHelper.getColor(dye.getTextureDiffuseColors()));
			ShapelessBasedRecipeBuilder.shapeless(result).requires(ModItems.UPGRADE_BASE.get()).requires(bag)
					.group(SophisticatedBackpacks.getRegistryName("sleeping_upgrade_from_comforts")).condition(comfortsLoaded)
					.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get()))
					.save(recipe -> consumer.accept(new ConditionalUnlock(recipe, List.of(comfortsLoaded, sleepingUpgradeEnabled))),
							SophisticatedBackpacks.getRL("compat/comforts/sleeping_upgrade_" + dye.getName()));
		}
	}

	private record ConditionalUnlock(FinishedRecipe recipe, List<ICondition> conditions) implements FinishedRecipe {
		@Override
		public void serializeRecipeData(JsonObject json) {
			recipe.serializeRecipeData(json);
		}

		@Override
		public ResourceLocation getId() {
			return recipe.getId();
		}

		@Override
		public RecipeSerializer<?> getType() {
			return recipe.getType();
		}

		@Override
		@Nullable
		public JsonObject serializeAdvancement() {
			JsonObject advancement = recipe.serializeAdvancement();
			if (advancement != null) {
				JsonArray serialized = new JsonArray();
				conditions.forEach(condition -> serialized.add(CraftingHelper.serialize(condition)));
				advancement.add("conditions", serialized);
			}
			return advancement;
		}

		@Override
		@Nullable
		public ResourceLocation getAdvancementId() {
			return recipe.getAdvancementId();
		}
	}

	private static void addChippedUpgradeRecipes(Consumer<FinishedRecipe> consumer) {
		addChippedUpgradeRecipe(consumer, ChippedCompat.BOTANIST_WORKBENCH_UPGRADE.get(),
				earth.terrarium.chipped.common.registry.ModBlocks.BOTANIST_WORKBENCH.get());
		addChippedUpgradeRecipe(consumer, ChippedCompat.GLASSBLOWER_UPGRADE.get(), earth.terrarium.chipped.common.registry.ModBlocks.GLASSBLOWER.get());
		addChippedUpgradeRecipe(consumer, ChippedCompat.CARPENTERS_TABLE_UPGRADE.get(),
				earth.terrarium.chipped.common.registry.ModBlocks.CARPENTERS_TABLE.get());
		addChippedUpgradeRecipe(consumer, ChippedCompat.LOOM_TABLE_UPGRADE.get(), earth.terrarium.chipped.common.registry.ModBlocks.LOOM_TABLE.get());
		addChippedUpgradeRecipe(consumer, ChippedCompat.MASON_TABLE_UPGRADE.get(), earth.terrarium.chipped.common.registry.ModBlocks.MASON_TABLE.get());
		addChippedUpgradeRecipe(consumer, ChippedCompat.ALCHEMY_BENCH_UPGRADE.get(), earth.terrarium.chipped.common.registry.ModBlocks.ALCHEMY_BENCH.get());
		addChippedUpgradeRecipe(consumer, ChippedCompat.TINKERING_TABLE_UPGRADE.get(), earth.terrarium.chipped.common.registry.ModBlocks.TINKERING_TABLE.get());
	}

	private static void addChippedUpgradeRecipe(Consumer<FinishedRecipe> consumer, BlockTransformationUpgradeItem upgrade, Block workbench) {
		ShapeBasedRecipeBuilder.shaped(upgrade).pattern(" W ").pattern("IBI").pattern(" R ").define('B', ModItems.UPGRADE_BASE.get())
				.define('R', Tags.Items.DUSTS_REDSTONE).define('I', Tags.Items.INGOTS_IRON).define('W', workbench)
				.unlockedBy(HAS_UPGRADE_BASE, has(ModItems.UPGRADE_BASE.get())).condition(new ModLoadedCondition(CompatModIds.CHIPPED)).save(consumer);
	}

	private static InventoryChangeTrigger.TriggerInstance hasLeather() {
		return inventoryTrigger(ItemPredicate.Builder.item().of(Tags.Items.LEATHER).build());
	}
}
